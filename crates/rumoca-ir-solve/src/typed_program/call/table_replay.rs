use super::super::program::wire::{TypedProgramWire, replay_owner_program};
use super::*;
use serde::Deserializer;

#[derive(Deserialize)]
struct OwnerWire {
    id: SolvePureCallOwnerId,
    identity: SolvePureCallIdentity,
    inputs: Box<[SolveValueType]>,
    outputs: Box<[SolvePureCallOutput]>,
    /// In the complete form, always present; in the wire form, absent
    /// exactly for an independent invocation, whose body is its declared
    /// source's.
    body: Option<TypedProgramWire>,
    body_source: Option<SolvePureCallOwnerId>,
    provenance: Span,
}

/// Rebuild one serialized recursive group through its construction.
/// The serialized group must equal the one its construction derives.
fn replay_group(
    owners: &mut Vec<SolvePureCallOwner>,
    groups: &mut Vec<SolveRecursiveGroup>,
    (arithmetic, recursion): (SolveArithmeticProfile, SolveRecursionProfile),
    members: &[OwnerWire],
    serialized: &SolveRecursiveGroup,
) -> Result<(), SolveProgramConstructionError> {
    let first = owners.len();
    if members.len() != (serialized.end() - serialized.start()) as usize
        || members.iter().enumerate().any(|(ordinal, member)| {
            member.id.index() as usize != first + ordinal || member.body_source.is_some()
        })
    {
        return Err(SolveProgramConstructionError::WireMismatch);
    }
    let interfaces = members
        .iter()
        .map(|member| {
            SolveRecursiveMember::new(
                member.identity,
                member.inputs.to_vec(),
                member.outputs.to_vec(),
                member.provenance,
            )
        })
        .collect();
    recursion::construct_group(
        owners,
        groups,
        arithmetic,
        recursion,
        interfaces,
        |ordinal, _, view| {
            let body = members[ordinal]
                .body
                .as_ref()
                .ok_or(SolveProgramConstructionError::WireMismatch)?;
            replay_owner_program(body, view, &members[ordinal].outputs, None)
        },
    )
    .and_then(|replayed| {
        (replayed == *serialized)
            .then_some(())
            .ok_or(SolveProgramConstructionError::WireMismatch)
    })
}

/// Rebuild an independent invocation as construction issues it
/// (`add_invocation_of`): a clone of its earlier declared source, sharing its
/// body and every fact derived from it, with its own id, identity, provenance
/// and proof witness. The source must be its own declaration with the
/// invocation's interface.
fn replay_invocation(
    owner: OwnerWire,
    source: SolvePureCallOwnerId,
    prior: &[SolvePureCallOwner],
) -> Result<SolvePureCallOwner, SolveProgramConstructionError> {
    let declared = prior
        .get(source.index() as usize)
        .filter(|declared| {
            declared.id == source
                && declared.body_source == Some(source)
                && *declared.inputs == *owner.inputs
                && *declared.outputs == *owner.outputs
        })
        .ok_or(SolveProgramConstructionError::WireMismatch)?;
    Ok(SolvePureCallOwner {
        proof_issuer: Arc::new(()),
        id: owner.id,
        identity: owner.identity,
        provenance: owner.provenance,
        ..declared.clone()
    })
}

/// Which form of the table a document holds: the complete form writes every
/// owner's body; the wire form writes none for an independent invocation.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum TableForm {
    Complete,
    Wire,
}

/// Rebuild one nonrecursive owner and re-derive its facts against prior owners.
/// An independent invocation is issued as a clone of its source: in the wire
/// form it writes no body, and in the complete form the body it writes must
/// equal its source's.
fn replay_single_owner(
    (arithmetic, forms, form): (SolveArithmeticProfile, SolvePureCallForms, TableForm),
    owner: OwnerWire,
    prior: &[SolvePureCallOwner],
) -> Result<SolvePureCallOwner, SolveProgramConstructionError> {
    require_owner_interface(arithmetic, &owner.inputs, &owner.outputs, owner.provenance)?;
    let invoked = owner.body_source.filter(|&source| source != owner.id);
    let interfaces = SolvePureCallTableView::primal(prior);
    let body = match (form, &owner.body, invoked) {
        (TableForm::Wire, None, Some(source)) => return replay_invocation(owner, source, prior),
        (TableForm::Complete, Some(body), Some(source)) => {
            let written =
                replay_owner_program(body, interfaces, &owner.outputs, Some(owner.provenance))?;
            let declared = prior.get(source.index() as usize);
            if declared.is_none_or(|declared| *declared.body != written) {
                return Err(SolveProgramConstructionError::WireMismatch);
            }
            return replay_invocation(owner, source, prior);
        }
        (_, Some(body), None) => body,
        _ => return Err(SolveProgramConstructionError::WireMismatch),
    };
    let body = replay_owner_program(body, interfaces, &owner.outputs, Some(owner.provenance))?;
    let input_coordinate =
        validate_owner_body(&body, &owner.inputs, &owner.outputs, owner.provenance)?;
    let directional = derive_directional_form(
        forms,
        &body,
        (&owner.inputs, &owner.outputs),
        prior,
        owner.provenance,
    )?;
    let reverse = derive_reverse_form(
        forms,
        &body,
        (&owner.inputs, &owner.outputs),
        prior,
        owner.provenance,
    )?;
    let projections = derive_value_projections(&body, owner.inputs.len(), &owner.outputs, prior);
    let affinity = derive_affinity(&body, owner.inputs.len(), owner.outputs.len(), prior);
    let assertion_flow =
        assertion_flow::derive(&body, owner.inputs.len(), &owner.outputs, interfaces);
    let articulated = articulated::derive(&body, &owner.inputs, &owner.outputs);
    let quaternion = quaternion::derive(&body, &owner.inputs, &owner.outputs);
    let body = Arc::new(body);
    let facts = Arc::new(CallFacts::deferred(
        Arc::clone(&body),
        owner.inputs.len(),
        owner.outputs.len(),
        prior,
    ));
    Ok(SolvePureCallOwner {
        proof_issuer: Arc::new(()),
        articulated,
        quaternion,
        input_coordinate,
        assertion_flow,
        facts,
        projections: projections.map(Arc::new),
        affinity: affinity.map(Arc::new),
        id: owner.id,
        identity: owner.identity,
        inputs: owner.inputs.into(),
        outputs: owner.outputs.into(),
        body,
        body_source: owner.body_source,
        directional,
        reverse,
        provenance: owner.provenance,
    })
}

/// The fields of a table document, in either form.
#[derive(Deserialize)]
pub(super) struct TableDocument {
    arithmetic: SolveArithmeticProfile,
    recursion: SolveRecursionProfile,
    forms: SolvePureCallForms,
    groups: Vec<SolveRecursiveGroup>,
    owners: Vec<OwnerWire>,
}

/// Rebuild a table from a document in `form` through its construction.
pub(super) fn replay_table(
    wire: TableDocument,
    form: TableForm,
) -> Result<SolvePureCallTable, SolveProgramConstructionError> {
    let mut owners: Vec<SolvePureCallOwner> = Vec::with_capacity(wire.owners.len());
    let mut groups = Vec::with_capacity(wire.groups.len());
    let mut pending_groups = wire.groups.iter().peekable();
    let mut wire_owners = wire.owners.into_iter().enumerate().peekable();
    while let Some((index, owner)) = wire_owners.next() {
        if let Some(group) = pending_groups.next_if(|group| group.start() as usize == index) {
            let rest = (group.end() - group.start()).saturating_sub(1) as usize;
            let members = std::iter::once(owner)
                .chain(wire_owners.by_ref().take(rest).map(|(_, member)| member))
                .collect::<Vec<_>>();
            replay_group(
                &mut owners,
                &mut groups,
                (wire.arithmetic, wire.recursion),
                &members,
                group,
            )?;
            continue;
        }
        if owner.id.index() as usize != index
            || owners.iter().any(|prior| prior.identity == owner.identity)
        {
            return Err(SolveProgramConstructionError::WireMismatch);
        }
        let replayed = replay_single_owner((wire.arithmetic, wire.forms, form), owner, &owners)?;
        owners.push(replayed);
    }
    if pending_groups.next().is_some() {
        return Err(SolveProgramConstructionError::WireMismatch);
    }
    Ok(SolvePureCallTable {
        arithmetic: wire.arithmetic,
        recursion: wire.recursion,
        forms: wire.forms,
        groups: groups.into(),
        owners: owners.into(),
        immutable_lineage: Arc::new(()),
    })
}

/// The complete form: every owner writes its body.
impl<'de> Deserialize<'de> for SolvePureCallTable {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        replay_table(
            TableDocument::deserialize(deserializer)?,
            TableForm::Complete,
        )
        .map_err(serde::de::Error::custom)
    }
}
