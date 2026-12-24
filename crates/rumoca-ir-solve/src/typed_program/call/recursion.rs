//! SOLVE-C62 recursive owner groups of one pure-call table.
//!
//! A group reserves the ids of every member before any member body exists,
//! so member bodies may call one another. Construction proves the members
//! form one recursive SCC, derives their dependency summaries as a least
//! fixed point, and bounds the stack one chain of active member invocations
//! may occupy by the execution profile's declared depth limit.

use super::assertion_flow::CheckedAssertionFlow;
use super::dependency::{self, SolveCallDependency};
use super::execution_reads::ExecutionReads;
use super::facts::{CallFacts, FactsRef};
use super::{
    SolvePureCallIdentity, SolvePureCallInterface, SolvePureCallOutput, SolvePureCallOutputKind,
    SolvePureCallOwner, SolvePureCallOwnerId, SolvePureCallTableView, next_owner_id,
    require_owner_interface, validate_owner_body,
};
use crate::typed_program::program::{SolveOperation, SolveProgramConstructionError, TypedProgram};
use crate::typed_program::types::{SolveArithmeticProfile, SolveValueType};
use rumoca_core::Span;
use serde::{Deserialize, Serialize};
use std::sync::Arc;

/// Recursion and stack limits declared by one execution environment profile
/// (SPEC_0047 §4.25).
///
/// `depth_limit` bounds the active member invocations of one recursive group
/// along a call chain; `frame_cell_budget` bounds that depth times the largest
/// member frame, in typed scalar cells.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct SolveRecursionProfile {
    depth_limit: u32,
    frame_cell_budget: u64,
}

impl SolveRecursionProfile {
    /// The hosted simulation profile.
    pub const HOSTED: Self = Self {
        depth_limit: 64,
        frame_cell_budget: 1 << 16,
    };

    #[must_use]
    pub const fn depth_limit(self) -> u32 {
        self.depth_limit
    }

    #[must_use]
    pub const fn frame_cell_budget(self) -> u64 {
        self.frame_cell_budget
    }
}

/// One constructed recursive owner group: the contiguous owner ids it
/// reserved, the depth limit its execution applies, and its largest member
/// frame.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct SolveRecursiveGroup {
    start: u32,
    end: u32,
    depth_limit: u32,
    frame_cells: u64,
}

impl SolveRecursiveGroup {
    #[must_use]
    pub const fn contains(&self, owner: SolvePureCallOwnerId) -> bool {
        self.start <= owner.index() && owner.index() < self.end
    }

    /// The largest number of member invocations one call chain may hold
    /// active at once.
    #[must_use]
    pub const fn depth_limit(&self) -> u32 {
        self.depth_limit
    }

    /// The largest member frame in typed scalar cells, nested regions included.
    #[must_use]
    pub const fn frame_cells(&self) -> u64 {
        self.frame_cells
    }

    pub(super) const fn start(&self) -> u32 {
        self.start
    }

    pub(super) const fn end(&self) -> u32 {
        self.end
    }
}

/// The typed interface of one group member, known before its body.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SolveRecursiveMember {
    identity: SolvePureCallIdentity,
    inputs: Vec<SolveValueType>,
    outputs: Vec<SolvePureCallOutput>,
    provenance: Span,
}

impl SolveRecursiveMember {
    #[must_use]
    pub const fn new(
        identity: SolvePureCallIdentity,
        inputs: Vec<SolveValueType>,
        outputs: Vec<SolvePureCallOutput>,
        provenance: Span,
    ) -> Self {
        Self {
            identity,
            inputs,
            outputs,
            provenance,
        }
    }

    pub(super) fn interface(&self) -> (Vec<SolveValueType>, Vec<SolvePureCallOutput>, Span) {
        (self.inputs.clone(), self.outputs.clone(), self.provenance)
    }
}

/// A reserved member visible to member bodies while the group is built.
#[derive(Debug)]
pub(in crate::typed_program) struct PendingOwner {
    id: SolvePureCallOwnerId,
    inputs: Arc<[SolveValueType]>,
    outputs: Arc<[SolvePureCallOutput]>,
    dependencies: Box<[Box<[SolveCallDependency]>]>,
    execution_reads: ExecutionReads,
    assertion_flow: CheckedAssertionFlow,
}

impl PendingOwner {
    pub(super) const fn id(&self) -> SolvePureCallOwnerId {
        self.id
    }

    pub(super) fn interface(&self) -> SolvePureCallInterface<'_> {
        SolvePureCallInterface {
            id: self.id,
            inputs: &self.inputs,
            outputs: &self.outputs,
            // A recursive group's owners carry no assigned state (#686 1b).
            state_inputs: &[],
            state_outputs: &[],
            runtime_tensor_inputs: &[],
            runtime_tensor_results: &[],
            facts: FactsRef::Held {
                dependencies: &self.dependencies,
                execution_reads: &self.execution_reads,
            },
            projections: None,
            affinity: None,
            assertion_flow: Some(&self.assertion_flow),
        }
    }
}

/// A recursive member carries no assigned state and declares no assertion:
/// it returns at least one value, and only values.
fn require_member_results(
    outputs: &[SolvePureCallOutput],
    provenance: Span,
) -> Result<(), SolveProgramConstructionError> {
    if outputs.is_empty() {
        return Err(SolveProgramConstructionError::EmptyCallOutput { provenance });
    }
    if outputs
        .iter()
        .any(|output| output.kind() != SolvePureCallOutputKind::Result)
    {
        return Err(SolveProgramConstructionError::RecursiveAssertion { provenance });
    }
    Ok(())
}

/// The largest member frame of `bodies`, in cells, once the profile's depth
/// limit of such frames is shown to fit its frame-cell budget.
fn require_frame_bound(
    profile: SolveRecursionProfile,
    bodies: &[TypedProgram],
    provenance: Span,
) -> Result<u64, SolveProgramConstructionError> {
    let frame_cells = bodies.iter().map(program_cells).max().unwrap_or(0);
    let stack_cells = u64::from(profile.depth_limit()).checked_mul(frame_cells);
    if stack_cells.is_none_or(|cells| cells > profile.frame_cell_budget()) {
        return Err(SolveProgramConstructionError::RecursionFrameBound { provenance });
    }
    Ok(frame_cells)
}

/// Construct one group after `owners`, building member `i`'s body with
/// `body(i, ids, view)`. Shared by the table builder and wire replay.
pub(super) fn construct_group(
    owners: &mut Vec<SolvePureCallOwner>,
    groups: &mut Vec<SolveRecursiveGroup>,
    arithmetic: SolveArithmeticProfile,
    profile: SolveRecursionProfile,
    members: Vec<SolveRecursiveMember>,
    mut body: impl FnMut(
        usize,
        &[SolvePureCallOwnerId],
        SolvePureCallTableView<'_>,
    ) -> Result<TypedProgram, SolveProgramConstructionError>,
) -> Result<SolveRecursiveGroup, SolveProgramConstructionError> {
    let provenance = members
        .first()
        .map(|member| member.provenance)
        .ok_or(SolveProgramConstructionError::MissingProvenance)?;
    let mut pending = Vec::with_capacity(members.len());
    for (ordinal, member) in members.iter().enumerate() {
        require_owner_interface(
            arithmetic,
            &member.inputs,
            &member.outputs,
            member.provenance,
        )?;
        require_member_results(&member.outputs, member.provenance)?;
        let duplicate = owners.iter().any(|owner| owner.identity == member.identity)
            || members[..ordinal]
                .iter()
                .any(|prior| prior.identity == member.identity);
        if duplicate {
            return Err(SolveProgramConstructionError::DuplicateCallIdentity {
                provenance: member.provenance,
            });
        }
        let id = next_owner_id(owners.len() + ordinal, member.provenance)?;
        pending.push(PendingOwner {
            id,
            inputs: member.inputs.clone().into(),
            outputs: member.outputs.clone().into(),
            dependencies: vec![Box::default(); member.outputs.len()].into(),
            execution_reads: ExecutionReads::recursive(),
            assertion_flow: CheckedAssertionFlow::empty(),
        });
    }
    let ids = pending.iter().map(PendingOwner::id).collect::<Vec<_>>();
    let bodies = (0..members.len())
        .map(|ordinal| {
            body(
                ordinal,
                &ids,
                SolvePureCallTableView::with_pending(owners, &pending),
            )
        })
        .collect::<Result<Vec<_>, _>>()?;
    require_one_recursive_component(&bodies, &ids, provenance)?;
    require_unobserved_callees(owners, &pending, &bodies, provenance)?;
    let coordinates = bodies
        .iter()
        .zip(&members)
        .map(|(body, member)| {
            if !body.runtime_tensor_results().is_empty() || !body.runtime_tensor_inputs().is_empty()
            {
                return Err(SolveProgramConstructionError::InvalidCallInterface {
                    provenance: member.provenance,
                });
            }
            validate_owner_body(body, &member.inputs, &member.outputs, member.provenance)
        })
        .collect::<Result<Vec<_>, _>>()?;
    least_dependencies(owners, &mut pending, &bodies)?;
    let frame_cells = require_frame_bound(profile, &bodies, provenance)?;
    let start = ids[0].index();
    for (((pending, member), body), input_coordinate) in pending
        .into_iter()
        .zip(members)
        .zip(bodies)
        .zip(coordinates)
    {
        owners.push(SolvePureCallOwner {
            proof_issuer: Arc::new(()),
            articulated: None,
            quaternion: None,
            input_coordinate,
            assertion_flow: Some(pending.assertion_flow),
            facts: Arc::new(CallFacts::derived(dependency::Execution {
                dependencies: pending.dependencies,
                execution_reads: pending.execution_reads,
            })),
            projections: None,
            affinity: None,
            id: pending.id,
            identity: member.identity,
            inputs: pending.inputs,
            outputs: pending.outputs,
            body: Arc::new(body),
            body_source: None,
            directional: None,
            reverse: None,
            provenance: member.provenance,
        });
    }
    let group = SolveRecursiveGroup {
        start,
        end: start + ids.len() as u32,
        depth_limit: profile.depth_limit(),
        frame_cells,
    };
    groups.push(group);
    Ok(group)
}

fn require_unobserved_callees(
    owners: &[SolvePureCallOwner],
    pending: &[PendingOwner],
    bodies: &[TypedProgram],
    provenance: Span,
) -> Result<(), SolveProgramConstructionError> {
    let view = SolvePureCallTableView::with_pending(owners, pending);
    let mut unobserved = true;
    for body in bodies {
        visit_calls(body, &mut |owner| {
            unobserved &= view.get(owner.index() as usize).is_some_and(|callee| {
                callee
                    .outputs
                    .iter()
                    .all(|output| output.kind() == SolvePureCallOutputKind::Result)
                    && callee
                        .assertion_flow
                        .is_some_and(|flow| flow.sources().is_empty())
            });
        });
    }
    unobserved
        .then_some(())
        .ok_or(SolveProgramConstructionError::RecursiveAssertion { provenance })
}

/// The member call graph must be exactly one SCC containing a cycle; a set
/// of members that could be issued in order is not a recursive group.
fn require_one_recursive_component(
    bodies: &[TypedProgram],
    ids: &[SolvePureCallOwnerId],
    provenance: Span,
) -> Result<(), SolveProgramConstructionError> {
    let start = ids[0].index();
    let edges = bodies
        .iter()
        .map(|body| {
            let mut callees = Vec::new();
            visit_calls(body, &mut |owner| {
                if let Some(member) = owner.index().checked_sub(start)
                    && (member as usize) < ids.len()
                {
                    callees.push(member as usize);
                }
            });
            callees
        })
        .collect::<Vec<_>>();
    let components = rumoca_core::dependency_first_sccs(&edges)
        .map_err(|_| SolveProgramConstructionError::InvalidRecursiveGroup { provenance })?;
    if matches!(components.as_slice(), [component] if component.recursive) {
        Ok(())
    } else {
        Err(SolveProgramConstructionError::InvalidRecursiveGroup { provenance })
    }
}

/// Least fixed point of the member summaries. Each iteration widens every
/// dependency to its whole input, so the lattice is the finite set of input
/// subsets per output and the iteration terminates.
fn least_dependencies(
    owners: &[SolvePureCallOwner],
    pending: &mut [PendingOwner],
    bodies: &[TypedProgram],
) -> Result<(), SolveProgramConstructionError> {
    loop {
        let mut next = Vec::with_capacity(bodies.len());
        for (body, member) in bodies.iter().zip(pending.iter()) {
            let view = SolvePureCallTableView::with_pending(owners, pending);
            let dependency::Execution {
                dependencies: derived,
                execution_reads: mut execution,
            } = dependency::derive_with_execution(
                body,
                member.inputs.len(),
                member.outputs.len(),
                view,
            )?;
            execution.retain_recursive_obligation();
            next.push((dependency::widen(derived), execution));
        }
        let mut changed = false;
        for (member, (dependencies, execution)) in pending.iter_mut().zip(next) {
            if member.execution_reads != execution {
                member.execution_reads = execution;
                changed = true;
            }
            if member.dependencies != dependencies {
                member.dependencies = dependencies;
                changed = true;
            }
        }
        if !changed {
            return Ok(());
        }
    }
}

/// Visit every owner a program calls, nested regions included.
pub(in crate::typed_program) fn visit_calls(
    program: &TypedProgram,
    visit: &mut impl FnMut(SolvePureCallOwnerId),
) {
    for operation in program.operations() {
        if let SolveOperation::Call { owner, .. } = operation.operation() {
            visit(*owner);
        }
        visit_regions(operation.operation(), &mut |region| {
            visit_calls(region, visit)
        });
    }
}

pub(super) fn visit_programs(program: &TypedProgram, visit: &mut impl FnMut(&TypedProgram)) {
    visit(program);
    for operation in program.operations() {
        visit_regions(operation.operation(), &mut |region| {
            visit_programs(region, visit)
        });
    }
}

fn visit_regions(op: &SolveOperation, visit: &mut impl FnMut(&TypedProgram)) {
    match op {
        SolveOperation::CheckAssertion {
            message: crate::SolveAssertionMessage::Captures { program },
            ..
        } => visit(program.body()),
        SolveOperation::AssignedConditional { program } => {
            visit(program.if_true().body());
            visit(program.if_false().body());
        }
        SolveOperation::Conditional {
            if_true,
            else_ifs,
            otherwise,
            ..
        } => {
            for region in crate::conditional_regions(if_true, else_ifs, otherwise) {
                visit(region.body());
            }
        }
        SolveOperation::Map { body, .. } => visit(body.body()),
        SolveOperation::Fold {
            transition,
            continuation,
            ..
        } => {
            visit(transition.body());
            if let Some(predicate) = continuation {
                visit(predicate.body());
            }
        }
        _ => {}
    }
}

/// The linked per-owner frame maxima for one pure-call table.
pub struct SpecializedFrames<'a> {
    table: &'a crate::SolvePureCallTable,
    frames: Box<[u64]>,
    forms: crate::SolvePureCallForms,
}

impl<'a> SpecializedFrames<'a> {
    pub fn from_linked_owners(
        table: &'a crate::SolvePureCallTable,
        frames: Vec<u64>,
        forms: crate::SolvePureCallForms,
    ) -> Option<Self> {
        (frames.len() == table.owners().len()).then_some(Self {
            table,
            frames: frames.into_boxed_slice(),
            forms,
        })
    }
}

#[derive(Clone, Copy)]
enum FrameUnits<'a> {
    Cells,
    HostBytes {
        specialized: &'a [u64],
        forms: crate::SolvePureCallForms,
    },
}

impl TypedProgram {
    /// The prepared host frame and its largest nested region, in bytes.
    pub fn host_workspace_bytes(&self) -> Option<u64> {
        let mut nested = Some(0);
        for operation in self.operations() {
            visit_regions(operation.operation(), &mut |region| {
                nested = nested
                    .zip(region.host_workspace_bytes())
                    .map(|(a, b)| a.max(b));
            });
        }
        self.host_frame_bytes()?.checked_add(nested?)
    }
}

/// Typed scalar cells one invocation of `program` holds: its slots and
/// registers plus every nested region's.
impl crate::SolvePureCallTable {
    /// The typed scalar cells of `owner`'s own frame: its slots, registers
    /// and assigned states, with every nested region (the bound recursion
    /// budgets use). A backend's frame for the owner may not exceed it.
    #[must_use]
    pub fn frame_cells(&self, owner: SolvePureCallOwnerId) -> Option<u64> {
        self.owner(owner).map(|owner| program_cells(owner.body()))
    }

    /// The cells reserved for one invocation of `owner`: its own frame plus
    /// the largest reservation among the owners it calls. This is an initial
    /// reservation, not a bound: a backend that lays several callees side by
    /// side in one frame (inlining) can need more, and then grows. A
    /// recursive group reserves its depth limit times its largest member
    /// frame, plus the largest reservation among the owners outside the group
    /// that its members call. `None` for an owner outside the table or a
    /// reservation that overflows.
    #[must_use]
    pub fn frame_reservation(&self, owner: SolvePureCallOwnerId) -> Option<u64> {
        let mut memo = vec![None; self.owners().len()];
        self.reservation(owner, FrameUnits::Cells, &mut memo)
    }

    /// The largest [`Self::frame_reservation`] of any owner: the initial
    /// frame-stack chunk a backend gives storage that runs this table.
    #[must_use]
    pub fn largest_frame_reservation(&self) -> u64 {
        let mut memo = vec![None; self.owners().len()];
        self.owners()
            .iter()
            .filter_map(|owner| self.reservation(owner.id(), FrameUnits::Cells, &mut memo))
            .max()
            .unwrap_or(0)
    }

    /// Maximum typed host workspace for the linked call forms.
    /// On failure the returned span names the owner whose workspace could
    /// not be bounded.
    pub fn host_workspace_bytes(
        &self,
        specialized: &SpecializedFrames<'_>,
    ) -> Result<usize, Option<Span>> {
        if !std::ptr::eq(self, specialized.table) {
            return Err(None);
        }
        let mut memo = vec![None; self.owners().len()];
        self.owners().iter().try_fold(0, |largest, owner| {
            let span = owner.provenance();
            let bytes = self
                .reservation(
                    owner.id(),
                    FrameUnits::HostBytes {
                        specialized: &specialized.frames,
                        forms: specialized.forms,
                    },
                    &mut memo,
                )
                .and_then(|length| usize::try_from(length).ok())
                .ok_or(Some(span))?;
            Ok(largest.max(bytes))
        })
    }

    /// Largest linked callee frame of an entered program, excluding storage
    /// belonging to the program and its regions.
    pub fn host_workspace_bytes_for_calls(
        &self,
        program: &TypedProgram,
        specialized: &SpecializedFrames<'_>,
    ) -> Option<u64> {
        if !std::ptr::eq(self, specialized.table) {
            return None;
        }
        let units = FrameUnits::HostBytes {
            specialized: &specialized.frames,
            forms: specialized.forms,
        };
        let mut memo = vec![None; self.owners().len()];
        let mut largest = Some(0);
        visit_calls(program, &mut |owner| {
            largest = largest
                .zip(self.reservation(owner, units, &mut memo))
                .map(|(seen, current)| seen.max(current));
        });
        largest
    }

    fn reservation(
        &self,
        owner: SolvePureCallOwnerId,
        units: FrameUnits<'_>,
        memo: &mut [Option<Option<u64>>],
    ) -> Option<u64> {
        let index = owner.index() as usize;
        if let Some(cells) = *memo.get(index)? {
            return cells;
        }
        // Outside an admitted recursive group a back edge has no finite bound.
        memo[index] = Some(None);
        let cells = match self.recursive_group(owner).copied() {
            Some(group) => {
                let frame = match units {
                    FrameUnits::Cells => group.frame_cells(),
                    FrameUnits::HostBytes { .. } => self.max_host_member_frame(&group, units)?,
                };
                let outside = self.outside_reservation(&group, units, memo)?;
                u64::from(group.depth_limit())
                    .checked_mul(frame)?
                    .checked_add(outside)?
            }
            None => {
                let mut callees = 0u64;
                for callee in self.reservation_callees(owner, units)? {
                    callees = callees.max(self.reservation(callee, units, memo)?);
                }
                self.owner_frame(owner, units)?.checked_add(callees)?
            }
        };
        memo[index] = Some(Some(cells));
        Some(cells)
    }

    fn max_host_member_frame(
        &self,
        group: &SolveRecursiveGroup,
        units: FrameUnits<'_>,
    ) -> Option<u64> {
        (group.start()..group.end()).try_fold(0, |largest, index| {
            let owner = SolvePureCallOwnerId::from_index(index);
            Some(largest.max(self.owner_frame(owner, units)?))
        })
    }

    fn owner_frame(&self, id: SolvePureCallOwnerId, units: FrameUnits<'_>) -> Option<u64> {
        let owner = self.owner(id)?;
        match units {
            FrameUnits::Cells => Some(program_cells(owner.body())),
            FrameUnits::HostBytes { specialized, forms } => {
                let primal = owner.body().host_workspace_bytes()?;
                let directional = if forms == crate::SolvePureCallForms::PrimalAndDirectional {
                    owner
                        .directional()
                        .map_or(Some(0), |owner| owner.body().host_workspace_bytes())?
                } else {
                    0
                };
                let specialized = *specialized.get(id.index() as usize)?;
                Some(primal.max(directional).max(specialized))
            }
        }
    }

    /// The largest reservation among the owners outside `group` that its
    /// members call.
    fn outside_reservation(
        &self,
        group: &SolveRecursiveGroup,
        units: FrameUnits<'_>,
        memo: &mut [Option<Option<u64>>],
    ) -> Option<u64> {
        let mut outside = 0u64;
        for member in (group.start()..group.end()).map(SolvePureCallOwnerId::from_index) {
            let callees = self.reservation_callees(member, units)?;
            for callee in callees
                .into_iter()
                .filter(|callee| !group.contains(*callee))
            {
                outside = outside.max(self.reservation(callee, units, memo)?);
            }
        }
        Some(outside)
    }

    fn reservation_callees(
        &self,
        id: SolvePureCallOwnerId,
        units: FrameUnits<'_>,
    ) -> Option<Vec<SolvePureCallOwnerId>> {
        let mut callees = self.callees(id)?;
        if matches!(
            units,
            FrameUnits::HostBytes {
                forms: crate::SolvePureCallForms::PrimalAndDirectional,
                ..
            }
        ) && let Some(owner) = self.owner(id)?.directional()
        {
            visit_calls(owner.body(), &mut |callee| callees.push(callee));
        }
        Some(callees)
    }

    /// The owners `owner`'s body calls, nested regions included.
    fn callees(&self, owner: SolvePureCallOwnerId) -> Option<Vec<SolvePureCallOwnerId>> {
        let mut callees = Vec::new();
        visit_programs(self.owner(owner)?.body(), &mut |program| {
            callees.extend(program.operations().iter().filter_map(|operation| {
                match operation.operation() {
                    SolveOperation::Call { owner, .. } => Some(*owner),
                    _ => None,
                }
            }));
        });
        Some(callees)
    }
}

fn program_cells(program: &TypedProgram) -> u64 {
    let own = program
        .slots()
        .iter()
        .map(|slot| u64::from(slot.value_type().scalar_count()))
        .chain(
            program
                .register_types()
                .iter()
                .map(|value_type| u64::from(value_type.scalar_count())),
        )
        .chain(
            program
                .assigned_state_types()
                .iter()
                .map(|value_type| 1 + u64::from(value_type.scalar_count())),
        )
        .sum::<u64>();
    let nested = program
        .operations()
        .iter()
        .map(|operation| match operation.operation() {
            SolveOperation::CheckAssertion {
                message: crate::SolveAssertionMessage::Captures { program },
                ..
            } => program_cells(program.body()),
            SolveOperation::AssignedConditional { program } => {
                program_cells(program.if_true().body()) + program_cells(program.if_false().body())
            }
            SolveOperation::Conditional {
                if_true,
                else_ifs,
                otherwise,
                ..
            } => crate::conditional_regions(if_true, else_ifs, otherwise)
                .map(|region| program_cells(region.body()))
                .sum(),
            SolveOperation::Map { body, .. } => program_cells(body.body()),
            SolveOperation::Fold {
                transition,
                continuation,
                ..
            } => {
                program_cells(transition.body())
                    + continuation
                        .as_ref()
                        .map_or(0, |predicate| program_cells(predicate.body()))
            }
            _ => 0,
        })
        .sum::<u64>();
    own + nested
}
