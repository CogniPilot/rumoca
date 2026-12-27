//! Collect one tuple of tensor leaves per iteration of a compact fold.
//! Ordinals index the result, while the body sees the source range values.

use super::*;

impl<'program> TypedProgramBuilder<'program> {
    /// Execute the body once per domain point, in order, collecting its
    /// results along leading domain axes. A fold keeps observations in the
    /// same iteration as their values, including under directional AD.
    pub fn collect_fold(
        &mut self,
        domain: &StructuredIndexDomain,
        captures: &[ProgramRegister<'program>],
        body_types: &[SolveValueType],
        provenance: Span,
        build: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<
            Vec<ProgramRegister<'region>>,
            SolveProgramConstructionError,
        >,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        require_map_domain(domain, self.arithmetic, provenance)?;
        let initial = body_types
            .iter()
            .map(|body_type| {
                let result = result_type(domain, body_type, provenance)?;
                empty_map_value(self, &result, provenance)
            })
            .collect::<Result<Vec<_>, _>>()?;
        self.fold(
            ordinal_domain(domain, provenance)?,
            &initial,
            captures,
            provenance,
            |builder, carried, captures, binders, outputs| {
                let source = source_binders(builder, domain, binders, provenance)?;
                let values = build(builder, captures, &source)?;
                store_iteration_results(
                    builder, body_types, carried, &values, binders, outputs, provenance,
                )
            },
        )
    }
}

pub(super) fn result_type(
    domain: &StructuredIndexDomain,
    body_type: &SolveValueType,
    provenance: Span,
) -> Result<SolveValueType, SolveProgramConstructionError> {
    let mut dimensions = domain
        .extents()
        .map_err(|_| SolveProgramConstructionError::InvalidMap { provenance })?
        .into_iter()
        .map(|extent| {
            u32::try_from(extent)
                .map_err(|_| SolveProgramConstructionError::InvalidMap { provenance })
        })
        .collect::<Result<Vec<_>, _>>()?;
    dimensions.extend_from_slice(body_type.dimensions());
    SolveValueType::tensor(body_type.element_type(), dimensions)
        .map_err(|_| SolveProgramConstructionError::InvalidMap { provenance })
}

fn store_iteration_results<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    body_types: &[SolveValueType],
    carried: &[ProgramSlot<'program>],
    values: &[ProgramRegister<'program>],
    binders: &[ProgramSlot<'program>],
    outputs: &[ProgramSlot<'program>],
    provenance: Span,
) -> Result<(), SolveProgramConstructionError> {
    let coordinates = binders
        .iter()
        .map(|binder| builder.load(*binder, provenance))
        .collect::<Result<Vec<_>, _>>()?;
    if values.len() != body_types.len() {
        return Err(SolveProgramConstructionError::InvalidMap { provenance });
    }
    for (((carried, value), output), body_type) in
        carried.iter().zip(values).zip(outputs).zip(body_types)
    {
        let carried = builder.load(*carried, provenance)?;
        let updated = if body_type.dimensions().is_empty() {
            builder.update_element(carried, *value, &coordinates, provenance)?
        } else {
            let axes = iteration_axes(&coordinates, body_type);
            builder.update_view(carried, *value, &axes, provenance)?
        };
        builder.store(*output, updated, provenance)?;
    }
    Ok(())
}

fn empty_map_value<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    value_type: &SolveValueType,
    provenance: Span,
) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
    let value = match value_type.element_type() {
        SolveScalarType::Real { .. } => SolveValue::real(builder.arithmetic, 0.0),
        SolveScalarType::Integer(_) => SolveValue::integer(builder.arithmetic, 0)
            .map_err(|_| SolveProgramConstructionError::ProfileMismatch { provenance })?,
        SolveScalarType::Boolean => SolveValue::boolean(false),
    };
    let value = builder.constant(value, provenance)?;
    builder.fill(value, value_type.dimensions().to_vec(), provenance)
}

pub(super) fn ordinal_domain(
    domain: &StructuredIndexDomain,
    provenance: Span,
) -> Result<StructuredIndexDomain, SolveProgramConstructionError> {
    let extents = domain
        .extents()
        .map_err(|_| SolveProgramConstructionError::InvalidMap { provenance })?;
    let mut ordinal = domain.clone();
    for (binder, extent) in ordinal.binders.iter_mut().zip(extents) {
        binder.lower = 1;
        binder.upper = i64::try_from(extent)
            .map_err(|_| SolveProgramConstructionError::InvalidMap { provenance })?;
        binder.step = 1;
    }
    Ok(ordinal)
}

pub(super) fn source_binders<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    domain: &StructuredIndexDomain,
    binders: &[ProgramSlot<'program>],
    provenance: Span,
) -> Result<Vec<ProgramSlot<'program>>, SolveProgramConstructionError> {
    domain
        .binders
        .iter()
        .zip(binders)
        .map(|(source, ordinal)| {
            let literal = |value| {
                SolveValue::integer(builder.arithmetic, value)
                    .map_err(|_| SolveProgramConstructionError::ProfileMismatch { provenance })
            };
            let one = literal(1)?;
            let start = literal(source.lower)?;
            let step = literal(source.step)?;
            let one = builder.constant(one, provenance)?;
            let start = builder.constant(start, provenance)?;
            let step = builder.constant(step, provenance)?;
            let ordinal = builder.load(*ordinal, provenance)?;
            let ordinal =
                builder.binary(SolveBinaryOperator::Subtract, ordinal, one, provenance)?;
            let offset =
                builder.binary(SolveBinaryOperator::Multiply, ordinal, step, provenance)?;
            let value = builder.binary(SolveBinaryOperator::Add, start, offset, provenance)?;
            let slot = builder.declare_slot(
                SolveValueType::scalar(SolveScalarType::integer(builder.arithmetic)),
                SolveStorageClass::MethodLocal,
                SolveSlotAccess::ReadWrite,
                provenance,
            )?;
            builder.store(slot, value, provenance)?;
            Ok(slot)
        })
        .collect()
}

/// The view of one iteration's value in a map's result: the iteration's
/// coordinates, then the whole extent of each axis of the body's value.
pub(super) fn iteration_axes<'program>(
    coordinates: &[ProgramRegister<'program>],
    body_type: &SolveValueType,
) -> Vec<ProgramTensorViewAxis<'program>> {
    let mut axes = coordinates
        .iter()
        .copied()
        .map(ProgramTensorViewAxis::Index)
        .collect::<Vec<_>>();
    axes.extend(
        body_type
            .dimensions()
            .iter()
            .map(|extent| ProgramTensorViewAxis::Span {
                origin: 0,
                extent: *extent,
            }),
    );
    axes
}
