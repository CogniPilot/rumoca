// SPDX-License-Identifier: Apache-2.0
//! Deployed straight-line Solve subset only. No inference about loops or
//! owners in the logical source, C placement, stack, timing or WCET.

use super::*;
use rumoca_ir_solve as solve;
use std::fmt::Write;

fn cells<'a>(mut types: impl Iterator<Item = &'a SolveValueType>) -> Option<u64> {
    types.try_fold(0_u64, |sum, ty| {
        sum.checked_add(u64::from(ty.scalar_count()))
    })
}

fn record_method(text: &mut String, method: &solve::SolveBlockMethod) -> Option<()> {
    let program = method.program();
    if program.runtime_tensor_count() != 0
        || !program.runtime_tensor_inputs().is_empty()
        || !program.runtime_tensor_results().is_empty()
        || !program.assigned_state_types().is_empty()
        || !program.assigned_state_inputs().is_empty()
        || !program.assigned_state_outputs().is_empty()
    {
        return None;
    }
    // Method slots already include the entire block prefix. Count it once.
    let slots = cells(program.slots().iter().map(solve::SolveSlot::value_type))?;
    let registers = cells(program.register_types().iter())?;
    writeln!(
        text,
        "method {} {} {slots} {registers} {}",
        source_method(method.kind()).name(),
        program.operations().len(),
        slots.checked_add(registers)?
    )
    .ok()?;
    record_indices(text, program)
}

fn record_indices(text: &mut String, program: &solve::TypedProgram) -> Option<()> {
    use solve::SolveOperation as O;
    let flow = program.integer_intervals();
    for (i, op) in program.operations().iter().enumerate() {
        let (aggregate, indices) = match op.operation() {
            O::Constant { .. }
            | O::Load { .. }
            | O::Store { .. }
            | O::Fill { .. }
            | O::ConstructAggregate { .. }
            | O::Binary {
                operator:
                    SolveBinaryOperator::Add
                    | SolveBinaryOperator::Subtract
                    | SolveBinaryOperator::Multiply,
                ..
            } => continue,
            O::ProjectElementDynamic {
                aggregate, indices, ..
            }
            | O::UpdateElement {
                aggregate, indices, ..
            } => (aggregate, indices),
            // Reject calls, nested execution, opaque kernels and new opcodes.
            _ => return None,
        };
        let dims = program
            .register_types()
            .get(aggregate.index())?
            .dimensions();
        if dims.is_empty()
            || dims.len() != indices.len()
            || flow.proven_subscript_axes(i).len() != dims.len()
        {
            return None;
        }
        for (axis, (&index, &size)) in indices.iter().zip(dims).enumerate() {
            let range = flow.register(index)?;
            writeln!(
                text,
                "axis {i} {axis} {} {} {size}",
                range.low(),
                range.high()
            )
            .ok()?;
        }
    }
    Some(())
}

impl RefinedAlgorithmBlock {
    /// Evidence for all six deployed methods or none. Header gives logical
    /// and deployed Solve digests. Each method row gives name, maximum number
    /// of executed Solve instructions (including one per bulk instruction),
    /// slot cells, register cells and their conservative simultaneous sum.
    /// Axis rows give zero-based instruction and axis, inclusive one-based
    /// Integer endpoints and extent. No bound on logical GALEC operations,
    /// arithmetic inside bulk instructions, physical bytes or execution time.
    #[must_use]
    pub fn deployed_resource_certificate(&self) -> Option<String> {
        self.fusion.as_ref()?;
        if !self.functions().owners().is_empty() {
            return None;
        }
        let mut text = format!(
            "rumoca.deployed-resources.v1 {} {}\n",
            self.logical_program().digest().ok()?,
            self.digest().ok()?
        );
        for method in self.methods() {
            record_method(&mut text, method)?;
        }
        Some(text)
    }

    /// Recompute from checked IR and require canonical identity, including
    /// every method and every axis. This replay shares Solve's interval facts.
    #[must_use]
    pub fn replay_deployed_resource_certificate(&self, report: &str) -> Option<String> {
        let expected = self.deployed_resource_certificate()?;
        (expected == report).then_some(expected)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_dynamic_coordinate_outside_its_extent_has_no_receipt() {
        let arithmetic = SolveArithmeticProfile::BINARY64;
        let span = Span::from_offsets(rumoca_core::SourceId::from_source_name("index.alg"), 1, 2);
        for index in [0, 1, 2, 3] {
            let program = solve::TypedProgram::construct(arithmetic, |builder| {
                let zero = builder.constant(SolveValue::real(arithmetic, 0.0), span)?;
                let array = builder.fill(zero, vec![2], span)?;
                let i = builder.constant(SolveValue::integer(arithmetic, index).unwrap(), span)?;
                builder.project_element_dynamic(array, &[i], span)?;
                Ok(())
            })
            .unwrap();
            assert_eq!(
                record_indices(&mut String::new(), &program).is_some(),
                (1..=2).contains(&index)
            );
        }
    }
}
