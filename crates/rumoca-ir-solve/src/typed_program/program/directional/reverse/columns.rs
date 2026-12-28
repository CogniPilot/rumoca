// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Construct the same primal and cotangent interface by contracting one
//! directional result at a time. The arithmetic order differs from a reverse
//! sweep, so a target must explicitly admit this implementation.

use super::*;
use crate::typed_program::SolvePureCallTable;
use pointwise::{domain_admitted, load_indices, tensor_domain};

impl SolvePureCallTable {
    /// Build a VJP from checked directional calls. Every nested call in this
    /// artifact addresses the directional namespace, never the primal one.
    /// Tensor seeds are mapped over their declared axes without forming a
    /// dense Jacobian. The caller must retain the root directional owner.
    pub fn forward_pullback(
        &self,
        id: SolvePureCallOwnerId,
    ) -> Result<Option<SolvePureCallReverseOwner>, SolveProgramConstructionError> {
        let Some(owner) = self.owner(id).filter(|owner| admitted(owner)) else {
            return Ok(None);
        };
        let (inputs, outputs) = pullback_interface(owner.inputs(), owner.outputs());
        let body = TypedProgram::construct_with_owner(
            self.arithmetic(),
            SolvePureCallTableView::directional(self.owners()),
            &outputs,
            |builder| build(builder, owner, &inputs, &outputs),
        )?;
        Ok(Some(SolvePureCallReverseOwner {
            inputs: inputs.into(),
            outputs: outputs.into(),
            body: Arc::new(body),
        }))
    }
}

fn admitted(owner: &SolvePureCallOwner) -> bool {
    let Some(tangent) = owner.directional() else {
        return false;
    };
    let body = tangent.body();
    body.assigned_state_inputs().is_empty()
        && body.assigned_state_outputs().is_empty()
        && body.runtime_tensor_inputs().is_empty()
        && body.runtime_tensor_results().is_empty()
        && owner
            .outputs()
            .iter()
            .all(|output| output.assertion_level().is_none())
        && owner
            .outputs()
            .iter()
            .any(SolvePureCallOutput::carries_tangent)
        && owner.inputs().iter().any(is_real)
        && owner.inputs().iter().filter(|ty| is_real(ty)).all(|ty| {
            ty.dimensions().is_empty() || domain_admitted(body.arithmetic(), ty, owner.provenance())
        })
}

fn build(
    builder: &mut TypedProgramBuilder<'_>,
    owner: &SolvePureCallOwner,
    inputs: &[SolveValueType],
    outputs: &[SolvePureCallOutput],
) -> Result<(), SolveProgramConstructionError> {
    let at = owner.provenance();
    let slots = declare_interface_slots(
        builder,
        inputs,
        SolveStorageClass::Input,
        SolveSlotAccess::ReadOnly,
        at,
    )?;
    let values = load_indices(builder, &slots, at)?;
    let results = outputs
        .iter()
        .map(|output| {
            builder.declare_slot(
                output.value_type().clone(),
                SolveStorageClass::Output,
                SolveSlotAccess::ReadWrite,
                at,
            )
        })
        .collect::<Result<Vec<_>, _>>()?;
    let (primal, gradients) = results.split_at(owner.outputs().len());
    let active = owner
        .inputs()
        .iter()
        .enumerate()
        .filter(|(_, ty)| is_real(ty));
    let mut publish = Some(primal);
    for ((index, ty), &slot) in active.zip(gradients) {
        let value = if ty.dimensions().is_empty() {
            let pair = evaluate(builder, owner, &values, Some((index, &[])))?;
            if let Some(slots) = publish.take() {
                publish_outputs(builder, owner, slots, &pair)?;
            }
            contract(builder, owner, &values, &pair)?
        } else {
            map_columns(builder, owner, &values, index, ty)?
        };
        builder.store(slot, value, at)?;
    }
    // With only array arguments the column calls live inside a Map. Obtain
    // their common primal once outside it. No tangent result escapes here.
    if let Some(slots) = publish {
        let pair = evaluate(builder, owner, &values, None)?;
        publish_outputs(builder, owner, slots, &pair)?;
    }
    Ok(())
}

fn publish_outputs<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    owner: &SolvePureCallOwner,
    outputs: &[ProgramSlot<'p>],
    pair: &[ProgramRegister<'p>],
) -> Result<(), SolveProgramConstructionError> {
    for (&slot, offset) in outputs
        .iter()
        .zip(directional_output_locations(owner.outputs()))
    {
        builder.store(slot, pair[offset], owner.provenance())?;
    }
    Ok(())
}

fn map_columns<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    owner: &SolvePureCallOwner,
    values: &[ProgramRegister<'p>],
    index: usize,
    ty: &SolveValueType,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let at = owner.provenance();
    builder.map(
        tensor_domain(ty.dimensions()),
        values,
        SolveValueType::scalar(ty.element_type()),
        at,
        |builder, captures, binders, output| {
            let values = load_indices(builder, captures, at)?;
            let indices = load_indices(builder, binders, at)?;
            let pair = evaluate(builder, owner, &values, Some((index, &indices)))?;
            let result = contract(builder, owner, &values, &pair)?;
            builder.store(output, result, at)
        },
    )
}

fn evaluate<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    owner: &SolvePureCallOwner,
    values: &[ProgramRegister<'p>],
    active: Option<(usize, &[ProgramRegister<'p>])>,
) -> Result<Vec<ProgramRegister<'p>>, SolveProgramConstructionError> {
    let at = owner.provenance();
    let mut arguments = Vec::new();
    for (index, ty) in owner.inputs().iter().enumerate() {
        arguments.push(values[index]);
        if !is_real(ty) {
            continue;
        }
        let seed = match active {
            Some((i, indices)) if index == i => {
                let one = builder.constant(SolveValue::real(builder.arithmetic, 1.0), at)?;
                if indices.is_empty() {
                    one
                } else {
                    let zero = DirectionalArithmetic::dense(builder).zero(ty, at)?;
                    builder.update_element(zero, one, indices, at)?
                }
            }
            _ => DirectionalArithmetic::dense(builder).zero(ty, at)?,
        };
        arguments.push(seed);
    }
    builder.call(owner.id(), &arguments, at)
}

fn contract<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    owner: &SolvePureCallOwner,
    values: &[ProgramRegister<'p>],
    pair: &[ProgramRegister<'p>],
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let provenance = owner.provenance();
    let mut seed = owner.inputs().len();
    let mut total = None;
    let offsets = directional_output_locations(owner.outputs());
    for (output, offset) in owner.outputs().iter().zip(offsets) {
        if !output.carries_tangent() {
            continue;
        }
        let product = builder.binary(
            SolveBinaryOperator::Multiply,
            values[seed],
            pair[offset + 1],
            provenance,
        )?;
        let term = if output.value_type().dimensions().is_empty() {
            product
        } else {
            builder.reduce(SolveReductionOperator::Sum, product, provenance)?
        };
        total = Some(match total {
            Some(sum) => builder.binary(SolveBinaryOperator::Add, sum, term, provenance)?,
            None => term,
        });
        seed += 1;
    }
    total.ok_or(SolveProgramConstructionError::InvalidCallInterface { provenance })
}
