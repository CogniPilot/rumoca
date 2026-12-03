//! The assigned-state interface of one pure-call owner (#686, MLS 3.7
//! §12.4.4): a record result's field the executed path may leave unwritten is
//! checked where it is read, so a call carries its state across.
//!
//! A carried result leaf exists only as a state output; it has no value
//! output, so no caller can read a value the path never wrote. A parameter
//! that may arrive absent receives one state per leaf and is read through it.

use super::registration::FunctionInterface;
use super::*;

/// Where one result leaf of an owner lives in its call's results.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ResultLeaf {
    /// The index among the call's value results.
    Value(usize),
    /// The index among the call's returned assigned states.
    State(usize),
}

/// One owner's assigned-state interface, in the order the owner declares it.
#[derive(Clone, Debug, Default)]
pub(crate) struct CarriedStates<'dae> {
    /// One per leaf of every parameter that may arrive absent, parameter order.
    pub(crate) inputs: Vec<solve::SolveValueType>,
    /// Each absent parameter's ordinal and its range of state inputs.
    pub(crate) parameters: Vec<(u32, Range<usize>)>,
    /// The owner's value inputs: every input leaf of a parameter that is not
    /// absent. An absent parameter is a state input only, so no caller has a
    /// value to pass for a field the executed path may not have written.
    pub(crate) value_inputs: Vec<solve::SolveValueType>,
    /// One per carried result leaf, result-layout order.
    pub(crate) outputs: Vec<solve::SolveValueType>,
    /// Every result leaf in result-layout order: its value or state index.
    pub(crate) leaves: Vec<ResultLeaf>,
    /// Each carried (conditional, value) and its range of state outputs.
    pub(crate) values: Vec<(CarriedValue<'dae>, Range<usize>)>,
    /// The result outputs whose record assembles at least one carried field.
    pub(crate) deferred_outputs: Vec<usize>,
}

/// A function value whose assigned state a conditional of the body carries.
pub(crate) type CarriedValue<'dae> = (dae::FunctionConditionalId<'dae>, dae::FunctionValueId<'dae>);

impl<'dae> CarriedStates<'dae> {
    /// Whether the owner carries no state at all, the case of every function
    /// whose body forwards no partial record field.
    pub(crate) fn is_empty(&self) -> bool {
        self.inputs.is_empty() && self.outputs.is_empty()
    }

    /// The state inputs of parameter `ordinal`, when it may arrive absent.
    pub(crate) fn parameter_states(&self, ordinal: u32) -> Option<Range<usize>> {
        self.parameters
            .iter()
            .find(|(parameter, _)| *parameter == ordinal)
            .map(|(_, range)| range.clone())
    }

    /// Where result leaf `leaf` lives. An owner with no layout (one built
    /// without a function body to carry from) returns every leaf as a value.
    pub(crate) fn leaf(&self, leaf: usize) -> Option<ResultLeaf> {
        if self.leaves.is_empty() {
            return Some(ResultLeaf::Value(leaf));
        }
        self.leaves.get(leaf).copied()
    }

    /// The number of value results: the result leaves that are not carried.
    pub(crate) fn value_leaf_count(&self) -> usize {
        self.leaves
            .iter()
            .filter(|leaf| matches!(leaf, ResultLeaf::Value(_)))
            .count()
    }

    /// The layout of `function`: its absent parameters' leaves (from the
    /// typed interface) and the leaves of every result field whose state its
    /// body carries (a `CarryAssigned` value assembled into a result record).
    pub(super) fn lower(
        view: dae::DaeView<'dae>,
        function: dae::FunctionView<'dae>,
        interface: &FunctionInterface<'dae>,
        arithmetic: solve::SolveArithmeticProfile,
    ) -> Result<Self, solve::SolveProgramConstructionError> {
        let mut states = Self::default();
        for &ordinal in function.absent_parameters() {
            let range = interface.parameter_range(ordinal as usize).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface {
                    provenance: function.declaration().span(),
                },
            )?;
            let start = states.inputs.len();
            states
                .inputs
                .extend(interface.inputs[range].iter().cloned());
            states
                .parameters
                .push((ordinal, start..states.inputs.len()));
        }
        for ordinal in 0..function.parameters().len() {
            if states.parameter_states(ordinal as u32).is_some() {
                continue;
            }
            let range = interface.parameter_range(ordinal).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface {
                    provenance: function.declaration().span(),
                },
            )?;
            states
                .value_inputs
                .extend(interface.inputs[range].iter().cloned());
        }
        let carried = carried_values(function.statements());
        let layout = &interface.result_layout;
        let mut carried_leaves = vec![false; layout.leaves.len()];
        let mut pending = Vec::new();
        for (output, rhs) in function.result_values().rhs_iter().enumerate() {
            let Some(expression) = view.expression(rhs) else {
                continue;
            };
            let dae::ExpressionOperation::Record(fields) = expression.operation() else {
                continue;
            };
            let Some(output_range) = layout.ranges.get(output).cloned() else {
                return Err(solve::SolveProgramConstructionError::InvalidCallOutput {
                    provenance: function.declaration().span(),
                });
            };
            let carried_fields = fields.iter().enumerate().filter_map(|(field, operand)| {
                carried_operand(view, operand, &carried).map(|value| (field, value))
            });
            for (field, value) in carried_fields {
                let range =
                    record_field_leaf_range(view, expression.value_type_id(), field, arithmetic)?;
                let leaves = output_range.start + range.start..output_range.start + range.end;
                carried_leaves[leaves.clone()].fill(true);
                pending.push((value, leaves));
                states.deferred_outputs.push(output);
            }
            states.deferred_outputs.dedup();
        }
        let (mut value, mut state) = (0, 0);
        for (leaf, carried) in carried_leaves.into_iter().enumerate() {
            if carried {
                states.outputs.push(layout.leaves[leaf].clone());
                states.leaves.push(ResultLeaf::State(state));
                state += 1;
            } else {
                states.leaves.push(ResultLeaf::Value(value));
                value += 1;
            }
        }
        for (carried, leaves) in pending {
            let mut outputs = leaves.clone().filter_map(|leaf| match states.leaves[leaf] {
                ResultLeaf::State(index) => Some(index),
                ResultLeaf::Value(_) => None,
            });
            let start = outputs.next().unwrap_or(0);
            let end = start + leaves.len();
            states.values.push((carried, start..end));
        }
        Ok(states)
    }
}

/// The (conditional, value) pairs whose state a function body carries.
fn carried_values<'dae>(statements: dae::FunctionStatements<'dae>) -> Vec<CarriedValue<'dae>> {
    let mut carried = Vec::new();
    collect_carried(statements, &mut carried);
    carried
}

fn collect_carried<'dae>(
    statements: dae::FunctionStatements<'dae>,
    carried: &mut Vec<CarriedValue<'dae>>,
) {
    for statement in statements {
        match statement {
            dae::FunctionStatementView::CarryAssigned {
                conditional, value, ..
            } => carried.push((conditional.id(), value)),
            dae::FunctionStatementView::Conditional { conditional } => {
                for branch in conditional.branches() {
                    collect_carried(branch.statements(), carried);
                }
                collect_carried(conditional.fallback().statements(), carried);
            }
            dae::FunctionStatementView::For { statements, .. } => {
                collect_carried(statements, carried);
            }
            _ => {}
        }
    }
}

/// The carried value a result record's field operand outputs, when it is the
/// output of a conditional value whose state the body carries.
pub(super) fn carried_operand<'dae>(
    view: dae::DaeView<'dae>,
    operand: dae::ExprId<'dae>,
    carried: &[CarriedValue<'dae>],
) -> Option<CarriedValue<'dae>> {
    match view.expression(operand)?.operation() {
        dae::ExpressionOperation::FunctionConditionalOutput {
            conditional, value, ..
        } if carried.contains(&(conditional, value)) => Some((conditional, value)),
        // A record field reads the value through its definition: the field is
        // carried when that definition is the carried conditional output.
        dae::ExpressionOperation::FunctionValue { definition, .. } => {
            match view.expression(definition.rhs())?.operation() {
                dae::ExpressionOperation::FunctionConditionalOutput {
                    conditional, value, ..
                } if carried.contains(&(conditional, value)) => Some((conditional, value)),
                _ => None,
            }
        }
        _ => None,
    }
}
