//! The directional form of one map.
//!
//! A scalar-bodied map stays pointwise: its primal and its tangent are each
//! one map over the source domain whose body replays the iteration and keeps
//! its lane, so every element's dependencies remain the elements its body
//! reads. A map with an aggregate body replays its iterations into a compact
//! fold carrying the primal and the tangent.

use super::*;

impl<'primal, 'program> DirectionalBuilder<'primal, 'program> {
    pub(super) fn derive_map(
        &mut self,
        domain: &StructuredIndexDomain,
        captures: &[SolveRegisterId],
        destination: SolveRegisterId,
        body: &SolveProgramRegion,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let value_type = self.primal.register_types()[destination.index()].clone();
        let body_type = body.outputs()[0].clone();
        let paired = self.context.paired;
        if body_type.dimensions().is_empty() {
            let captures = self.expanded_registers(captures, provenance)?;
            let lanes = if is_real(&value_type) { 2 } else { 1 };
            let available = self.available;
            let mut results = Vec::with_capacity(lanes);
            for lane in 0..lanes {
                results.push(lane_map(
                    self.builder,
                    domain,
                    &captures,
                    body,
                    lane,
                    available,
                    paired,
                )?);
            }
            return self.bind_expanded(&[destination], &results, provenance);
        }
        let body_types = vec![body_type; if is_real(&value_type) { 2 } else { 1 }];
        let captures = self.expanded_registers(captures, provenance)?;
        let available = self.available;
        let result = self.builder.collect_fold(
            domain,
            &captures,
            &body_types,
            provenance,
            |builder, captures, binders| {
                let mut inputs = captures.to_vec();
                inputs.extend_from_slice(binders);
                replay_iteration(builder, body, &inputs, available, paired)
            },
        )?;
        self.bind_expanded(&[destination], &result, provenance)
    }
}

/// One lane (primal 0, tangent 1) of a scalar-bodied map's directional form.
fn lane_map<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    domain: &StructuredIndexDomain,
    captures: &[ProgramRegister<'program>],
    body: &SolveProgramRegion,
    lane: usize,
    available: SolvePureCallTableView<'_>,
    paired: bool,
) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
    let provenance = body.provenance();
    builder.map(
        domain.clone(),
        captures,
        body.outputs()[0].clone(),
        provenance,
        |builder, captures, binders, output| {
            let mut inputs = captures.to_vec();
            inputs.extend_from_slice(binders);
            let values = replay_iteration(builder, body, &inputs, available, paired)?;
            let value = values
                .get(lane)
                .ok_or(SolveProgramConstructionError::InvalidMap { provenance })?;
            builder.store(output, *value, provenance)
        },
    )
}

fn replay_iteration<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    region: &SolveProgramRegion,
    inputs: &[ProgramSlot<'program>],
    available: SolvePureCallTableView<'_>,
    paired: bool,
) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
    let provenance = region.provenance();
    let slots = iteration_slots(builder, region, inputs)?;
    let result = slots[region.inputs().len()];
    let mut directional = DirectionalBuilder {
        primal: region.body(),
        builder,
        slots,
        registers: vec![None; region.body().register_types().len()],
        assigned_states: vec![None; region.body().assigned_state_types().len()],
        state_inputs: assigned_state::interface_offsets(region.body().assigned_state_inputs()),
        state_outputs: assigned_state::interface_offsets(region.body().assigned_state_outputs()),
        available,
        context: DirectionalContext {
            paired,
            outputs: &[],
            locations: &[],
        },
    };
    directional.derive_all()?;
    let primal = builder.load(result.primal, provenance)?;
    let mut values = vec![primal];
    if let Some(tangent) = result.tangent {
        values.push(builder.load(tangent, provenance)?);
    }
    Ok(values)
}

fn iteration_slots<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    region: &SolveProgramRegion,
    inputs: &[ProgramSlot<'program>],
) -> Result<Vec<Directional<ProgramSlot<'program>>>, SolveProgramConstructionError> {
    let provenance = region.provenance();
    let mut inputs = inputs.iter().copied();
    let mut slots = Vec::new();
    for (index, slot) in region.body().slots().iter().enumerate() {
        let real = is_real(slot.value_type()) && slot.storage() != SolveStorageClass::Constant;
        let (primal, tangent) = if index < region.inputs().len() {
            let mut next = || {
                inputs
                    .next()
                    .ok_or(SolveProgramConstructionError::InvalidMap { provenance })
            };
            (next()?, real.then(&mut next).transpose()?)
        } else {
            let mut declare = || {
                builder.declare_slot(
                    slot.value_type().clone(),
                    SolveStorageClass::MethodLocal,
                    slot.access(),
                    slot.provenance(),
                )
            };
            (declare()?, real.then(&mut declare).transpose()?)
        };
        slots.push(Directional { primal, tangent });
    }
    if inputs.next().is_some() {
        return Err(SolveProgramConstructionError::InvalidMap { provenance });
    }
    Ok(slots)
}
