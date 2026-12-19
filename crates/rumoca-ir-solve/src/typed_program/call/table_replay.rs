use super::super::program::wire::{TypedProgramWire, replay_owner_program};
use super::*;
use serde::Deserializer;

#[derive(Deserialize)]
struct OwnerWire {
    id: SolvePureCallOwnerId,
    identity: SolvePureCallIdentity,
    inputs: Box<[SolveValueType]>,
    outputs: Box<[SolvePureCallOutput]>,
    body: TypedProgramWire,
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
            replay_owner_program(
                &members[ordinal].body,
                view,
                &members[ordinal].outputs,
                None,
            )
        },
    )
    .and_then(|replayed| {
        (replayed == *serialized)
            .then_some(())
            .ok_or(SolveProgramConstructionError::WireMismatch)
    })
}

/// An owner claims a declared body only as its own declaration or as an
/// invocation of an earlier declared owner whose interface and body it repeats.
fn require_body_source(
    owner: &OwnerWire,
    body: &TypedProgram,
    prior: &[SolvePureCallOwner],
) -> Result<(), SolveProgramConstructionError> {
    let Some(source) = owner.body_source else {
        return Ok(());
    };
    if source == owner.id {
        return Ok(());
    }
    let declared = prior.get(source.index() as usize).filter(|declared| {
        declared.id == source
            && declared.body_source == Some(source)
            && *declared.inputs == *owner.inputs
            && *declared.outputs == *owner.outputs
            && *declared.body == *body
    });
    declared
        .map(|_| ())
        .ok_or(SolveProgramConstructionError::WireMismatch)
}

/// Rebuild one nonrecursive owner and re-derive its facts against prior owners.
fn replay_single_owner(
    (arithmetic, forms): (SolveArithmeticProfile, SolvePureCallForms),
    owner: OwnerWire,
    prior: &[SolvePureCallOwner],
) -> Result<SolvePureCallOwner, SolveProgramConstructionError> {
    require_owner_interface(arithmetic, &owner.inputs, &owner.outputs, owner.provenance)?;
    let interfaces = SolvePureCallTableView::primal(prior);
    let body = replay_owner_program(
        &owner.body,
        interfaces,
        &owner.outputs,
        Some(owner.provenance),
    )?;
    let input_coordinate =
        validate_owner_body(&body, &owner.inputs, &owner.outputs, owner.provenance)?;
    require_body_source(&owner, &body, prior)?;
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
    let execution = dependency::derive_with_execution(
        &body,
        owner.inputs.len(),
        owner.outputs.len(),
        interfaces,
    )?;
    let projections = derive_value_projections(&body, owner.inputs.len(), &owner.outputs, prior);
    let affinity = derive_affinity(&body, owner.inputs.len(), owner.outputs.len(), prior);
    let assertion_flow =
        assertion_flow::derive(&body, owner.inputs.len(), &owner.outputs, interfaces);
    Ok(SolvePureCallOwner {
        proof_issuer: Arc::new(()),
        articulated: articulated::derive(&body, &owner.inputs, &owner.outputs),
        quaternion: quaternion::derive(&body, &owner.inputs, &owner.outputs),
        input_coordinate,
        assertion_flow,
        dependencies: execution.dependencies.into(),
        execution_reads: Arc::new(execution.execution_reads),
        projections: projections.map(Arc::new),
        affinity: affinity.map(Arc::new),
        id: owner.id,
        identity: owner.identity,
        inputs: owner.inputs.into(),
        outputs: owner.outputs.into(),
        body: Arc::new(body),
        body_source: owner.body_source,
        directional,
        reverse,
        provenance: owner.provenance,
    })
}

impl<'de> Deserialize<'de> for SolvePureCallTable {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        #[derive(Deserialize)]
        struct Wire {
            arithmetic: SolveArithmeticProfile,
            recursion: SolveRecursionProfile,
            forms: SolvePureCallForms,
            groups: Vec<SolveRecursiveGroup>,
            owners: Vec<OwnerWire>,
        }

        let wire = Wire::deserialize(deserializer)?;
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
                )
                .map_err(serde::de::Error::custom)?;
                continue;
            }
            if owner.id.index() as usize != index {
                return Err(serde::de::Error::custom(
                    SolveProgramConstructionError::WireMismatch,
                ));
            }
            if owners.iter().any(|prior| prior.identity == owner.identity) {
                return Err(serde::de::Error::custom(
                    SolveProgramConstructionError::WireMismatch,
                ));
            }
            let replayed = replay_single_owner((wire.arithmetic, wire.forms), owner, &owners)
                .map_err(serde::de::Error::custom)?;
            owners.push(replayed);
        }
        if pending_groups.next().is_some() {
            return Err(serde::de::Error::custom(
                SolveProgramConstructionError::WireMismatch,
            ));
        }
        Ok(Self {
            arithmetic: wire.arithmetic,
            recursion: wire.recursion,
            forms: wire.forms,
            groups: groups.into(),
            owners: owners.into(),
            immutable_lineage: Arc::new(()),
        })
    }
}
