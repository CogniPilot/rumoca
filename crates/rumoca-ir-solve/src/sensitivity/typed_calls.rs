//! Whole-leaf switching dependence of an actual typed call invocation.
//! Tensor extents are not expanded. A fixed-point pass over finite dependence
//! bits covers arbitrary static fold extents; binder coordinates are static.
use super::{AdmittedRelation, Dependence, RelationOperand, SensitivityRefusal};
use crate::{
    CompareOp, SolveAssignedStateOperation, SolveCompareOperator, SolveOperation,
    SolveProgramRegion, SolvePureCallOwnerId, SolvePureCallTable, SolveRegisterId,
    SolveRuntimeTensorOperation, SolveStorageClass, SolveValueKind, TypedProgram,
};
use rumoca_core::Span;
use std::collections::HashSet;

#[derive(Debug, Clone, Copy, Default, PartialEq)]
pub(super) struct Fact {
    pub(super) dependence: Dependence,
    pub(super) exact: Option<RelationOperand>,
}

impl Fact {
    pub(super) const UNKNOWN: Self = Self {
        dependence: Dependence::STATE,
        exact: None,
    };

    pub(super) fn join(self, other: Self) -> Self {
        Self {
            dependence: self.dependence.union(other.dependence),
            exact: if self.exact == other.exact {
                self.exact
            } else {
                None
            },
        }
    }

    fn controlled(self, control: Self) -> Self {
        Self {
            dependence: self.dependence.union(control.dependence),
            exact: if control.dependence == Dependence::NONE {
                self.exact
            } else {
                None
            },
        }
    }

    fn combined(values: impl IntoIterator<Item = Self>) -> Self {
        Self {
            dependence: values
                .into_iter()
                .fold(Dependence::NONE, |all, value| all.union(value.dependence)),
            exact: None,
        }
    }

    fn constant(value: SolveValueKind) -> Self {
        let exact = match value {
            SolveValueKind::Real64(bits) => Some(f64::from_bits(bits)),
            SolveValueKind::Real32(bits) => Some(f64::from(f32::from_bits(bits))),
            SolveValueKind::Integer(value) if value as f64 as i128 == i128::from(value) => {
                Some(value as f64)
            }
            _ => None,
        }
        .map(RelationOperand::Constant);
        Self {
            dependence: Dependence::NONE,
            exact,
        }
    }
}

#[derive(Clone, Copy, Default)]
struct AssignedFact {
    presence: Fact,
    value: Fact,
}

impl AssignedFact {
    const UNKNOWN: Self = Self {
        presence: Fact::UNKNOWN,
        value: Fact::UNKNOWN,
    };
    fn join(self, other: Self, control: Fact) -> Self {
        Self {
            presence: self.presence.join(other.presence).controlled(control),
            value: self.value.join(other.value).controlled(control),
        }
    }
}

#[derive(Clone, Copy)]
struct TensorFact {
    shape: Fact,
    values: Fact,
}

impl TensorFact {
    const UNKNOWN: Self = Self {
        shape: Fact::UNKNOWN,
        values: Fact::UNKNOWN,
    };
    fn join(self, other: Self, control: Fact) -> Self {
        Self {
            shape: self.shape.join(other.shape).controlled(control),
            values: self.values.join(other.values).controlled(control),
        }
    }
    fn elements(self) -> Fact {
        self.shape.join(self.values)
    }
}

#[derive(Clone, Default)]
struct Results {
    values: Vec<Fact>,
    states: Vec<AssignedFact>,
    tensors: Vec<TensorFact>,
}

impl Results {
    fn join(&mut self, other: Self, control: Fact) {
        for (value, other) in self.values.iter_mut().zip(other.values) {
            *value = value.join(other).controlled(control);
        }
        for (state, other) in self.states.iter_mut().zip(other.states) {
            *state = state.join(other, control);
        }
        for (tensor, other) in self.tensors.iter_mut().zip(other.tensors) {
            *tensor = tensor.join(other, control);
        }
    }
}

pub(super) fn analyze(
    table: &SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    directional: bool,
    inputs: Vec<Fact>,
    relations: &mut Vec<AdmittedRelation>,
    span: Option<Span>,
) -> Result<Vec<Fact>, SensitivityRefusal> {
    let mut scan = Scan {
        table,
        relations,
        active: HashSet::new(),
        directional,
    };
    scan.call(
        owner,
        Results {
            values: inputs,
            ..Results::default()
        },
        span,
    )
    .map(|out| out.values)
}

struct Scan<'a> {
    table: &'a SolvePureCallTable,
    relations: &'a mut Vec<AdmittedRelation>,
    active: HashSet<SolvePureCallOwnerId>,
    directional: bool,
}

struct Frame {
    slots: Vec<Fact>,
    registers: Vec<Fact>,
    states: Vec<AssignedFact>,
    tensors: Vec<TensorFact>,
    state_outputs: Vec<AssignedFact>,
    tensor_outputs: Vec<TensorFact>,
}

impl Frame {
    fn values(&self, registers: &[SolveRegisterId]) -> Vec<Fact> {
        registers
            .iter()
            .map(|register| self.registers[register.index()])
            .collect()
    }
    fn combined(&self, operation: &SolveOperation) -> Fact {
        let mut dependence = Dependence::NONE;
        operation.visit_input_registers(|register| {
            dependence = dependence.union(self.registers[register.index()].dependence)
        });
        Fact {
            dependence,
            exact: None,
        }
    }
}

impl Scan<'_> {
    fn call(
        &mut self,
        owner: SolvePureCallOwnerId,
        inputs: Results,
        span: Option<Span>,
    ) -> Result<Results, SensitivityRefusal> {
        if !self.active.insert(owner) {
            // A recursive summary needs an inter-owner fixed point; do not
            // mistake an unfinished traversal for a proof of no switching.
            return Err(SensitivityRefusal::UnprovedPureCallRelation { span });
        }
        let called = self
            .table
            .owner(owner)
            .ok_or(SensitivityRefusal::UnprovedPureCallRelation { span })?;
        let body = if self.directional {
            called
                .directional()
                .ok_or(SensitivityRefusal::UnprovedPureCallRelation { span })?
                .body()
        } else {
            called.body()
        };
        let result = self.program(body, inputs);
        self.active.remove(&owner);
        result
    }

    fn program(
        &mut self,
        body: &TypedProgram,
        inputs: Results,
    ) -> Result<Results, SensitivityRefusal> {
        let mut values = inputs.values.into_iter();
        let slots: Vec<_> = body
            .slots()
            .iter()
            .map(|slot| {
                if slot.storage() == SolveStorageClass::Input {
                    values.next().unwrap_or(Fact::UNKNOWN)
                } else {
                    Fact::UNKNOWN
                }
            })
            .collect();
        let mut frame = Frame {
            slots,
            registers: vec![Fact::UNKNOWN; body.register_types().len()],
            states: vec![AssignedFact::UNKNOWN; body.assigned_state_types().len()],
            tensors: vec![TensorFact::UNKNOWN; body.runtime_tensor_count()],
            state_outputs: vec![AssignedFact::UNKNOWN; body.assigned_state_outputs().len()],
            tensor_outputs: vec![TensorFact::UNKNOWN; body.runtime_tensor_results().len()],
        };
        for (cell, value) in frame.tensors.iter_mut().zip(inputs.tensors) {
            *cell = value;
        }
        for spanned in body.operations() {
            self.step(
                &mut frame,
                &inputs.states,
                spanned.operation(),
                spanned.provenance(),
            )?;
        }
        Ok(Results {
            values: body
                .slots()
                .iter()
                .filter(|slot| slot.storage() == SolveStorageClass::Output)
                .map(|slot| frame.slots[slot.id().index()])
                .collect(),
            states: frame.state_outputs,
            tensors: frame.tensor_outputs,
        })
    }

    fn relation(
        &mut self,
        lhs: Fact,
        rhs: Fact,
        op: SolveCompareOperator,
        span: Span,
    ) -> Result<(), SensitivityRefusal> {
        if lhs.dependence.union(rhs.dependence).switches() {
            return Err(SensitivityRefusal::SwitchingSurface { span: Some(span) });
        }
        if let (Some(lhs), Some(rhs)) = (lhs.exact, rhs.exact) {
            let op = match op {
                SolveCompareOperator::Equal => CompareOp::Eq,
                SolveCompareOperator::NotEqual => CompareOp::Ne,
                SolveCompareOperator::Less => CompareOp::Lt,
                SolveCompareOperator::LessEqual => CompareOp::Le,
                SolveCompareOperator::Greater => CompareOp::Gt,
                SolveCompareOperator::GreaterEqual => CompareOp::Ge,
            };
            let relation = AdmittedRelation {
                lhs,
                rhs,
                op,
                span: Some(span),
            };
            if relation.requested_slot().is_some() && !self.relations.contains(&relation) {
                self.relations.push(relation);
            }
        }
        Ok(())
    }

    fn control(&self, fact: Fact, span: Span) -> Result<(), SensitivityRefusal> {
        if fact.dependence.switches() {
            return Err(SensitivityRefusal::SwitchingSurface { span: Some(span) });
        }
        Ok(())
    }

    fn region(
        &mut self,
        region: &SolveProgramRegion,
        mut inputs: Results,
    ) -> Result<Results, SensitivityRefusal> {
        // The extra inputs of a map/fold are static binder coordinates.
        inputs.values.resize(region.inputs().len(), Fact::default());
        self.program(region.body(), inputs)
    }

    fn step(
        &mut self,
        frame: &mut Frame,
        state_inputs: &[AssignedFact],
        operation: &SolveOperation,
        span: Span,
    ) -> Result<(), SensitivityRefusal> {
        let result = match operation {
            SolveOperation::Load { destination, slot } => {
                frame.registers[destination.index()] = frame.slots[slot.index()];
                return Ok(());
            }
            SolveOperation::Store { slot, source } => {
                frame.slots[slot.index()] = frame.registers[source.index()];
                return Ok(());
            }
            SolveOperation::Constant { value, .. } => Fact::constant(value.kind()),
            SolveOperation::Compare {
                lhs, rhs, operator, ..
            } => {
                self.relation(
                    frame.registers[lhs.index()],
                    frame.registers[rhs.index()],
                    *operator,
                    span,
                )?;
                frame.combined(operation)
            }
            SolveOperation::Select { condition, .. } => {
                self.control(frame.registers[condition.index()], span)?;
                frame.combined(operation)
            }
            SolveOperation::Call { .. } => return self.call_operation(frame, operation, span),
            SolveOperation::Map { captures, body, .. } => {
                let out = self.region(
                    body,
                    Results {
                        values: frame.values(captures),
                        ..Results::default()
                    },
                )?;
                Fact::combined(out.values)
            }
            SolveOperation::Conditional { .. } => return self.conditional(frame, operation, span),
            SolveOperation::AssignedConditional { .. } => {
                return self.assigned_conditional(frame, operation, span);
            }
            SolveOperation::Fold { .. } => return self.fold(frame, operation, span),
            SolveOperation::AssignedState { operation } => {
                assigned(frame, state_inputs, operation);
                return Ok(());
            }
            SolveOperation::RuntimeTensor { tensor } => {
                runtime_tensor(frame, tensor);
                return Ok(());
            }
            SolveOperation::CheckAssertion {
                condition,
                captures,
                message,
                ..
            } => {
                // A failed guard is a possible source fault; its message body
                // still owns the relations it evaluates.
                if let crate::SolveAssertionMessage::Captures { program } = message {
                    self.region(
                        program,
                        Results {
                            values: frame.values(captures),
                            ..Results::default()
                        },
                    )?;
                }
                let _ = condition;
                frame.combined(operation)
            }
            _ => frame.combined(operation),
        };
        operation.visit_output_registers(|dst| frame.registers[dst.index()] = result);
        Ok(())
    }
    fn call_operation(
        &mut self,
        frame: &mut Frame,
        operation: &SolveOperation,
        span: Span,
    ) -> Result<(), SensitivityRefusal> {
        let SolveOperation::Call {
            owner,
            arguments,
            destinations,
            state_arguments,
            state_destinations,
            runtime_arguments,
            runtime_destinations,
            ..
        } = operation
        else {
            return Err(SensitivityRefusal::UnprovedPureCallRelation { span: Some(span) });
        };

        let out = self.call(
            *owner,
            Results {
                values: frame.values(arguments),
                states: state_arguments
                    .iter()
                    .map(|state| frame.states[state.index()])
                    .collect(),
                tensors: runtime_arguments
                    .iter()
                    .map(|tensor| frame.tensors[tensor.index()])
                    .collect(),
            },
            Some(span),
        )?;
        for (dst, value) in destinations.iter().zip(out.values) {
            frame.registers[dst.index()] = value;
        }
        for (dst, value) in state_destinations.iter().zip(out.states) {
            frame.states[dst.index()] = value;
        }
        for (dst, value) in runtime_destinations.iter().zip(out.tensors) {
            frame.tensors[dst.index()] = value;
        }
        Ok(())
    }

    fn conditional(
        &mut self,
        frame: &mut Frame,
        operation: &SolveOperation,
        span: Span,
    ) -> Result<(), SensitivityRefusal> {
        let SolveOperation::Conditional {
            condition,
            captures,
            destinations,
            if_true,
            else_ifs,
            otherwise,
        } = operation
        else {
            return Err(SensitivityRefusal::UnprovedPureCallRelation { span: Some(span) });
        };

        let control = frame.registers[condition.index()];
        self.control(control, span)?;
        let input = Results {
            values: frame.values(captures),
            ..Results::default()
        };
        let mut out = self.region(if_true, input.clone())?;
        let mut next = input;
        let mut control = control;
        for arm in else_ifs {
            let guard = self.region(arm.guard(), next)?;
            let (predicate, captures) = guard
                .values
                .split_first()
                .ok_or(SensitivityRefusal::UnprovedPureCallRelation { span: Some(span) })?;
            self.control(*predicate, span)?;
            control = control.join(*predicate);
            next = Results {
                values: captures.to_vec(),
                ..Results::default()
            };
            let result = self.region(arm.body(), next.clone())?;
            out.join(result, control);
        }
        out.join(self.region(otherwise, next)?, control);
        for (dst, value) in destinations.iter().zip(out.values) {
            frame.registers[dst.index()] = value;
        }
        Ok(())
    }

    fn assigned_conditional(
        &mut self,
        frame: &mut Frame,
        operation: &SolveOperation,
        span: Span,
    ) -> Result<(), SensitivityRefusal> {
        let SolveOperation::AssignedConditional { program } = operation else {
            return Err(SensitivityRefusal::UnprovedPureCallRelation { span: Some(span) });
        };

        let control = frame.registers[program.condition().index()];
        self.control(control, span)?;
        let inputs = Results {
            values: frame.values(program.captures()),
            states: program
                .state_captures()
                .iter()
                .map(|state| frame.states[state.index()])
                .collect(),
            tensors: vec![],
        };
        let mut out = self.region(program.if_true(), inputs.clone())?;
        out.join(self.region(program.if_false(), inputs)?, control);
        for (dst, value) in program.destinations().iter().zip(out.values) {
            frame.registers[dst.index()] = value;
        }
        for (dst, value) in program.state_destinations().iter().zip(out.states) {
            frame.states[dst.index()] = value;
        }
        Ok(())
    }

    fn fold(
        &mut self,
        frame: &mut Frame,
        operation: &SolveOperation,
        span: Span,
    ) -> Result<(), SensitivityRefusal> {
        let SolveOperation::Fold {
            initial,
            captures,
            state_captures,
            destinations,
            transition,
            continuation,
            ..
        } = operation
        else {
            return Err(SensitivityRefusal::UnprovedPureCallRelation { span: Some(span) });
        };

        let mut carries = frame.values(initial);
        let captures = frame.values(captures);
        let states: Vec<_> = state_captures
            .iter()
            .map(|state| frame.states[state.index()])
            .collect();
        loop {
            let inputs = Results {
                values: carries.iter().chain(&captures).copied().collect(),
                states: states.clone(),
                tensors: vec![],
            };
            let control = if let Some(region) = continuation {
                let out = self.region(region, inputs.clone())?;
                let fact = out.values.first().copied().unwrap_or(Fact::UNKNOWN);
                self.control(fact, span)?;
                fact
            } else {
                Fact::default()
            };
            let out = self.region(transition, inputs)?;
            let next: Vec<_> = carries
                .iter()
                .zip(out.values)
                .map(|(old, new)| old.join(new).controlled(control))
                .collect();
            if next == carries {
                break;
            }
            carries = next;
        }
        for (dst, value) in destinations.iter().zip(carries) {
            frame.registers[dst.index()] = value;
        }
        Ok(())
    }
}

fn assigned(frame: &mut Frame, inputs: &[AssignedFact], op: &SolveAssignedStateOperation) {
    use SolveAssignedStateOperation::*;
    match op {
        Absent { destination, .. } => frame.states[destination.index()] = AssignedFact::default(),
        Present {
            destination,
            source,
        } => {
            frame.states[destination.index()] = AssignedFact {
                presence: Fact::default(),
                value: frame.registers[source.index()],
            }
        }
        Input { destination, input } => {
            frame.states[destination.index()] =
                inputs.get(*input).copied().unwrap_or(AssignedFact::UNKNOWN)
        }
        Output { output, source } => frame.state_outputs[*output] = frame.states[source.index()],
        IsPresent {
            destination,
            source,
        } => frame.registers[destination.index()] = frame.states[source.index()].presence,
        ProjectChecked {
            destination,
            source,
            ..
        } => frame.registers[destination.index()] = frame.states[source.index()].value,
        AllPresent {
            destination,
            sources,
        } => {
            frame.registers[destination.index()] = Fact::combined(
                sources
                    .iter()
                    .map(|state| frame.states[state.index()].presence),
            )
        }
    }
}

fn runtime_tensor(frame: &mut Frame, op: &SolveRuntimeTensorOperation) {
    use SolveRuntimeTensorOperation::*;
    let read = |id: SolveRegisterId| frame.registers[id.index()];
    match op {
        Fill {
            destination,
            element,
            lengths,
            ..
        } => {
            frame.tensors[destination.index()] = TensorFact {
                shape: Fact::combined(lengths.iter().map(|id| read(*id))),
                values: read(*element),
            }
        }
        Constrain {
            destination,
            tensor,
            ..
        } => frame.tensors[destination.index()] = frame.tensors[tensor.index()],
        Size {
            destination,
            tensor,
            axis,
        } => {
            frame.registers[destination.index()] =
                frame.tensors[tensor.index()].shape.join(read(*axis))
        }
        Sum {
            destination,
            tensor,
        } => frame.registers[destination.index()] = frame.tensors[tensor.index()].elements(),
        Index {
            destination,
            tensor,
            indices,
        } => {
            frame.registers[destination.index()] = frame.tensors[tensor.index()]
                .elements()
                .join(Fact::combined(indices.iter().map(|id| read(*id))))
        }
        ProjectView {
            destination,
            tensor,
            axes,
            ..
        } => {
            frame.registers[destination.index()] =
                frame.tensors[tensor.index()]
                    .elements()
                    .join(Fact::combined(
                        axes.iter()
                            .filter_map(|axis| axis.index_register())
                            .map(read),
                    ))
        }
        UpdateElement {
            destination,
            tensor,
            indices,
            element,
        } => {
            let prior = frame.tensors[tensor.index()];
            frame.tensors[destination.index()] = TensorFact {
                shape: prior.shape,
                values: prior.values.join(Fact::combined(
                    indices.iter().map(|id| read(*id)).chain([read(*element)]),
                )),
            };
        }
        Publish { output, tensor } => frame.tensor_outputs[*output] = frame.tensors[tensor.index()],
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        SolveArithmeticProfile, SolvePureCallIdentity, SolvePureCallOutput, SolveScalarType,
        SolveValue, SolveValueType,
    };
    use std::num::NonZeroU64;

    fn compare_owner() -> (SolvePureCallTable, SolvePureCallOwnerId) {
        let profile = SolveArithmeticProfile::BINARY64;
        let real = SolveValueType::scalar(SolveScalarType::real(profile));
        let span = Span::from_offsets(
            rumoca_core::SourceId::from_source_name("sensitivity_typed.mo"),
            0,
            1,
        );
        let table = SolvePureCallTable::construct(profile, |table| {
            table.add_owner(
                SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
                vec![real.clone(), real.clone()],
                vec![SolvePureCallOutput::result(real)],
                span,
                |builder, inputs, outputs| {
                    let x = builder.load(inputs[0], span)?;
                    let p = builder.load(inputs[1], span)?;
                    let zero = builder.constant(SolveValue::real(profile, 0.0), span)?;
                    let condition =
                        builder.compare(SolveCompareOperator::Greater, p, zero, span)?;
                    let value = builder.select(condition, x, zero, span)?;
                    builder.store(outputs[0], value, span)
                },
            )?;
            Ok(())
        })
        .unwrap();
        let owner = table.owners()[0].id();
        (table, owner)
    }

    #[test]
    fn parameter_only_comparison_does_not_inherit_unrelated_state_dependency() {
        let (table, owner) = compare_owner();
        let mut relations = Vec::new();
        let p = Fact {
            dependence: Dependence::CHOSEN,
            exact: Some(RelationOperand::Parameter(3)),
        };
        let result = analyze(
            &table,
            owner,
            false,
            vec![Fact::UNKNOWN, p],
            &mut relations,
            None,
        )
        .unwrap();
        assert!(result[0].dependence.has(Dependence::STATE));
        assert_eq!(relations.len(), 1);
        assert_eq!(relations[0].requested_slot(), Some(3));
    }

    #[test]
    fn comparison_of_dynamic_actual_refuses() {
        let (table, owner) = compare_owner();
        let result = analyze(
            &table,
            owner,
            false,
            vec![Fact::default(), Fact::UNKNOWN],
            &mut Vec::new(),
            None,
        );
        assert!(matches!(
            result,
            Err(SensitivityRefusal::SwitchingSurface { .. })
        ));
    }
}
