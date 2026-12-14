//! Conditional regions, ordered guard rebinds, and their replay contract.

use super::*;

/// One `elseif` arm of a [`SolveOperation::Conditional`].
///
/// Every region of the chain reads the whole capture tuple as it stands when
/// the region runs. The guard returns a scalar Boolean followed by one value
/// for each capture position in `rebinds`, which are strictly ascending. A
/// position the guard does not rebind keeps its latest value: the chain's
/// capture, or the value the last earlier guard rebound it to, including a
/// guard whose decision was false (see [`SolveChainSource`]). The
/// body returns the conditional's destinations. Construction checks both
/// interfaces (see [`TypedProgramBuilder::conditional_arm`]).
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveConditionalArm {
    pub(super) guard: SolveProgramRegion,
    pub(super) rebinds: Box<[usize]>,
    pub(super) body: SolveProgramRegion,
}

impl SolveConditionalArm {
    #[must_use]
    pub const fn guard(&self) -> &SolveProgramRegion {
        &self.guard
    }

    #[must_use]
    pub const fn body(&self) -> &SolveProgramRegion {
        &self.body
    }

    /// The capture positions this guard rebinds, strictly ascending; guard
    /// output `1 + i` is the new value of position `rebinds()[i]`.
    #[must_use]
    pub fn rebinds(&self) -> &[usize] {
        &self.rebinds
    }

    /// Whether the guard only decides: it rebinds no capture position.
    #[must_use]
    pub fn guard_is_transparent(&self) -> bool {
        self.rebinds.is_empty()
    }

    /// A guard returns its decision followed by the declared capture values.
    fn rebinds_match(&self, captures: &[SolveValueType]) -> bool {
        let Some((decision, rebound)) = self.guard.outputs().split_first() else {
            return false;
        };
        *decision == SolveValueType::scalar(SolveScalarType::Boolean)
            && valid_rebind_positions(&self.rebinds, captures.len())
            && rebound.len() == self.rebinds.len()
            && rebound
                .iter()
                .zip(&self.rebinds)
                .all(|(value_type, &position)| *value_type == captures[position])
    }
}

fn valid_rebind_positions(positions: &[usize], captures: usize) -> bool {
    positions.windows(2).all(|pair| pair[0] < pair[1])
        && positions.last().is_none_or(|&last| last < captures)
}

/// Where a chain region reads one capture position from.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveChainSource {
    /// The conditional's own capture at that position.
    Capture,
    /// Output `output` of the guard of `else_ifs[arm]`.
    Rebind { arm: usize, output: usize },
}

/// A printer reads each arm with the source of every capture position its
/// guard and its body read. Every earlier guard ran before a region, whatever
/// it decided, so a position reads the last of them that rebound it: one
/// forward pass over a table of current sources, snapshotted before and after
/// each guard. The last arm's `body_reads` are also what `otherwise` reads.
pub(super) fn serialize_arms<S: serde::Serializer>(
    arms: &[SolveConditionalArm],
    serializer: S,
) -> Result<S::Ok, S::Error> {
    #[derive(Serialize)]
    struct PrintedArm<'a> {
        guard: &'a SolveProgramRegion,
        rebinds: &'a [usize],
        body: &'a SolveProgramRegion,
        guard_reads: Vec<SolveChainSource>,
        body_reads: Vec<SolveChainSource>,
    }
    use serde::ser::SerializeSeq;
    let mut sequence = serializer.serialize_seq(Some(arms.len()))?;
    let captures = arms.first().map_or(0, |arm| arm.guard.inputs().len());
    let mut current = vec![SolveChainSource::Capture; captures];
    for (index, arm) in arms.iter().enumerate() {
        let guard_reads = current.clone();
        for (output, &position) in arm.rebinds.iter().enumerate() {
            current[position] = SolveChainSource::Rebind {
                arm: index,
                output: output + 1,
            };
        }
        sequence.serialize_element(&PrintedArm {
            guard: &arm.guard,
            rebinds: &arm.rebinds,
            body: &arm.body,
            guard_reads,
            body_reads: current.clone(),
        })?;
    }
    sequence.end()
}

/// What an `elseif` guard writes while [`TypedProgramBuilder::conditional_arm`]
/// builds it: its decision, and a value for each capture position its
/// producer declared it rebinds. Each is written exactly once.
pub struct SolveGuardOutputs<'region> {
    decision: ProgramSlot<'region>,
    decided: bool,
    positions: Box<[usize]>,
    slots: Vec<ProgramSlot<'region>>,
    written: Vec<bool>,
    provenance: Span,
}

impl<'region> SolveGuardOutputs<'region> {
    /// The capture positions this guard rebinds, ascending.
    #[must_use]
    pub fn positions(&self) -> &[usize] {
        &self.positions
    }

    /// Store the arm's decision, once.
    pub fn decide(
        &mut self,
        region: &mut TypedProgramBuilder<'region>,
        taken: ProgramRegister<'region>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        if std::mem::replace(&mut self.decided, true) {
            return Err(SolveProgramConstructionError::InvalidRegion {
                provenance: self.provenance,
            });
        }
        region.store(self.decision, taken, provenance)
    }

    /// Rebind capture `position`, one of [`Self::positions`], to `value` for
    /// every later region, once.
    pub fn rebind(
        &mut self,
        region: &mut TypedProgramBuilder<'region>,
        position: usize,
        value: ProgramRegister<'region>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let invalid = SolveProgramConstructionError::InvalidRegion {
            provenance: self.provenance,
        };
        let index = self
            .positions
            .binary_search(&position)
            .map_err(|_| invalid.clone())?;
        if std::mem::replace(&mut self.written[index], true) {
            return Err(invalid);
        }
        region.store(self.slots[index], value, provenance)
    }

    fn is_complete(&self) -> bool {
        self.decided && self.written.iter().all(|&written| written)
    }
}

/// A conditional's regions in source order: `if_true`, each arm's guard and
/// then its body, and `otherwise`. No branch is selected or executed.
pub fn conditional_regions<'a>(
    if_true: &'a SolveProgramRegion,
    else_ifs: &'a [SolveConditionalArm],
    otherwise: &'a SolveProgramRegion,
) -> impl Iterator<Item = &'a SolveProgramRegion> {
    std::iter::once(if_true)
        .chain(else_ifs.iter().flat_map(|arm| [&arm.guard, &arm.body]))
        .chain(std::iter::once(otherwise))
}

impl<'program> TypedProgramBuilder<'program> {
    pub fn conditional(
        &mut self,
        condition: ProgramRegister<'program>,
        captures: &[ProgramRegister<'program>],
        output_types: Vec<SolveValueType>,
        provenance: Span,
        build_true: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
        build_false: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        self.conditional_chain(
            condition,
            captures,
            (Vec::new(), output_types),
            provenance,
            build_true,
            build_false,
        )
    }

    /// `if condition then … elseif … else …` over one capture tuple, with
    /// `else_ifs` built by [`Self::conditional_arm`] over the same captures
    /// and output types.
    pub fn conditional_chain(
        &mut self,
        condition: ProgramRegister<'program>,
        captures: &[ProgramRegister<'program>],
        (else_ifs, output_types): (Vec<SolveConditionalArm>, Vec<SolveValueType>),
        provenance: Span,
        build_true: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
        build_false: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let condition_type = self.register_type(condition, provenance)?;
        if condition_type.element_type() != SolveScalarType::Boolean
            || !condition_type.dimensions().is_empty()
            || output_types
                .iter()
                .any(|value_type| !value_type.belongs_to(self.arithmetic))
        {
            return Err(SolveProgramConstructionError::InvalidRegion { provenance });
        }
        let input_types = self.capture_types(captures, provenance)?;
        let if_true = self.build_region(
            input_types.clone(),
            output_types.clone(),
            provenance,
            build_true,
        )?;
        let if_false = self.build_region(input_types, output_types, provenance, build_false)?;
        self.conditional_from_regions(condition, captures, if_true, else_ifs, if_false, provenance)
    }

    /// One `elseif` arm over `captures`. The producer declares `rebinds`,
    /// the capture positions its guard rebinds, ascending and unique; the
    /// guard returns its decision and one value of the capture's type per
    /// declared position. It is issued once: `guard` decides through
    /// [`SolveGuardOutputs::decide`] and writes every declared position
    /// through [`SolveGuardOutputs::rebind`], each exactly once, on normal
    /// completion. A position it does not rebind keeps its latest value for
    /// the regions after it. `body` reads the tuple and writes
    /// `output_types`.
    pub fn conditional_arm(
        &self,
        captures: &[ProgramRegister<'program>],
        rebinds: &[usize],
        output_types: Vec<SolveValueType>,
        provenance: Span,
        guard: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &mut SolveGuardOutputs<'region>,
        ) -> Result<(), SolveProgramConstructionError>,
        body: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<SolveConditionalArm, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let input_types = self.capture_types(captures, provenance)?;
        let invalid = SolveProgramConstructionError::InvalidRegion { provenance };
        if !valid_rebind_positions(rebinds, input_types.len()) {
            return Err(invalid);
        }
        let guard_outputs = std::iter::once(SolveValueType::scalar(SolveScalarType::Boolean))
            .chain(
                rebinds
                    .iter()
                    .map(|&position| input_types[position].clone()),
            )
            .collect();
        let guard = self.build_region(
            input_types.clone(),
            guard_outputs,
            provenance,
            |region, inputs, outputs| {
                let (&decision, slots) = outputs.split_first().ok_or(invalid.clone())?;
                let mut written = SolveGuardOutputs {
                    decision,
                    decided: false,
                    positions: rebinds.into(),
                    slots: slots.to_vec(),
                    written: vec![false; slots.len()],
                    provenance,
                };
                guard(region, inputs, &mut written)?;
                if written.is_complete() {
                    Ok(())
                } else {
                    Err(invalid.clone())
                }
            },
        )?;
        let body = self.build_region(input_types, output_types, provenance, body)?;
        Ok(SolveConditionalArm {
            guard,
            rebinds: rebinds.into(),
            body,
        })
    }

    fn capture_types(
        &self,
        captures: &[ProgramRegister<'program>],
        provenance: Span,
    ) -> Result<Vec<SolveValueType>, SolveProgramConstructionError> {
        captures
            .iter()
            .map(|capture| self.register_type(*capture, provenance).cloned())
            .collect()
    }

    pub(super) fn check_conditional_regions(
        &self,
        condition: ProgramRegister<'program>,
        captures: &[ProgramRegister<'program>],
        if_true: &SolveProgramRegion,
        if_false: &SolveProgramRegion,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let condition_type = self.register_type(condition, provenance)?;
        let capture_types = captures
            .iter()
            .map(|capture| self.register_type(*capture, provenance).cloned())
            .collect::<Result<Vec<_>, _>>()?;
        if condition_type.element_type() != SolveScalarType::Boolean
            || !condition_type.dimensions().is_empty()
            || if_true.inputs != if_false.inputs
            || if_true.outputs != if_false.outputs
            || capture_types.as_slice() != if_true.inputs.as_ref()
            || if_true.body.arithmetic() != self.arithmetic
            || if_false.body.arithmetic() != self.arithmetic
            || if_true.provenance != provenance
            || if_false.provenance != provenance
        {
            return Err(SolveProgramConstructionError::InvalidRegion { provenance });
        }
        Ok(())
    }

    pub(super) fn conditional_from_regions(
        &mut self,
        condition: ProgramRegister<'program>,
        captures: &[ProgramRegister<'program>],
        if_true: SolveProgramRegion,
        else_ifs: Vec<SolveConditionalArm>,
        if_false: SolveProgramRegion,
        provenance: Span,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        self.check_conditional_regions(condition, captures, &if_true, &if_false, provenance)?;
        let without_assigned_state = |region: &SolveProgramRegion| {
            region.body.assigned_state_inputs().is_empty()
                && region.body.assigned_state_outputs().is_empty()
        };
        let arm_is_valid = |arm: &SolveConditionalArm| {
            [&arm.guard, &arm.body].into_iter().all(|region| {
                region.inputs == if_true.inputs
                    && region.body.arithmetic() == self.arithmetic
                    && region.provenance == provenance
                    && without_assigned_state(region)
            }) && arm.rebinds_match(&if_true.inputs)
                && arm.body.outputs == if_true.outputs
        };
        if !without_assigned_state(&if_true)
            || !without_assigned_state(&if_false)
            || !else_ifs.iter().all(arm_is_valid)
        {
            return Err(SolveProgramConstructionError::InvalidRegion { provenance });
        }
        let destinations = if_true
            .outputs
            .iter()
            .cloned()
            .map(|value_type| self.issue_register(value_type, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        self.push(
            SolveOperation::Conditional {
                condition: condition.id,
                captures: captures
                    .iter()
                    .map(|capture| capture.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                destinations: destinations
                    .iter()
                    .map(|destination| destination.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                if_true: Box::new(if_true),
                else_ifs: else_ifs.into_boxed_slice(),
                otherwise: Box::new(if_false),
            },
            provenance,
        );
        Ok(destinations)
    }
}
