//! Bridge model row literals to the compact typed invocation.

use std::collections::BTreeMap;
use std::sync::Arc;

use rumoca_ir_solve::{
    LinearOp, Reg, RegisterVersionProgram, SolveOperation, SolvePureCallOutputKind,
    SolvePureCallOwner, SolvePureCallSite, SolveScalarType, SolveStorageClass, SolveValueType,
};

use super::{IntegerVector, LiteralCallInputs, SolvePureCallTable};

/// The exact literal vector operands of a scalar call. A call with no
/// imported vectors can still reach literals constructed inside its body.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub struct ScalarLiteralInputs {
    owner: u32,
    outputs: usize,
    values: Vec<(usize, IntegerInput)>,
}

#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
enum IntegerInput {
    Literal(IntegerVector),
    NullaryResult(u32),
}

impl ScalarLiteralInputs {
    pub fn output_count(&self) -> usize {
        self.outputs
    }

    /// Inputs supplied by the complete result of an exact nullary call.
    /// The caller still needs a proof that the producer returns a literal.
    pub fn nullary_result_inputs(&self) -> impl Iterator<Item = (usize, u32)> + '_ {
        self.values.iter().filter_map(|(index, input)| match input {
            IntegerInput::NullaryResult(owner) => Some((*index, *owner)),
            IntegerInput::Literal(_) => None,
        })
    }

    pub fn in_program(row: &[LinearOp]) -> BTreeMap<usize, Self> {
        let candidates = row.iter().enumerate().filter_map(|(position, op)| {
            let LinearOp::PureCall {
                site, input_starts, ..
            } = op
            else {
                return None;
            };
            Some((position, site, input_starts.as_ref()))
        });
        let versions = candidates
            .clone()
            .any(|(_, site, _)| site.inputs().iter().any(super::is_integer_vector))
            .then(|| RegisterVersionProgram::derive(row))
            .flatten();
        candidates
            .map(|(position, site, starts)| {
                (
                    position,
                    Self::read(row, versions.as_ref(), position, site, starts),
                )
            })
            .collect()
    }

    fn read(
        row: &[LinearOp],
        versions: Option<&RegisterVersionProgram>,
        operation: usize,
        site: &SolvePureCallSite,
        starts: &[Reg],
    ) -> Self {
        let values = versions.map_or_else(Vec::new, |versions| {
            starts
                .iter()
                .zip(site.inputs())
                .enumerate()
                .filter_map(|(index, (&start, ty))| {
                    let literal = literal_vector(row, versions, operation, start, ty)
                        .map(IntegerInput::Literal)
                        .or_else(|| nullary_result(row, versions, operation, start, ty))?;
                    Some((index, literal))
                })
                .collect()
        });
        Self {
            owner: site.owner().index(),
            outputs: site.outputs().len(),
            values,
        }
    }

    pub(crate) fn enter<'table>(
        &self,
        table: &'table SolvePureCallTable,
        site: &SolvePureCallSite,
    ) -> Option<LiteralCallInputs<'table>> {
        if self.owner != site.owner().index() || !table.matches_site(site) {
            return None;
        }
        let mut scope = LiteralCallInputs::entry(table, site.owner())?;
        for (index, input) in &self.values {
            scope.inputs[*index] = match input {
                IntegerInput::Literal(values) => Some(values.clone()),
                IntegerInput::NullaryResult(owner) => table
                    .owners()
                    .get(*owner as usize)
                    .and_then(constant_integer_result),
            };
        }
        Some(scope)
    }
}

/// Recognize a complete integer tensor returned by a nullary call. The
/// reaching-write proof fixes the owner before its body is checked.
fn nullary_result(
    row: &[LinearOp],
    versions: &RegisterVersionProgram,
    operation: usize,
    start: Reg,
    ty: &SolveValueType,
) -> Option<IntegerInput> {
    if !super::is_integer_vector(ty) {
        return None;
    }
    let first = start as usize;
    let end = first.checked_add(ty.scalar_count() as usize)?;
    let operand = versions
        .operations()
        .get(operation)?
        .operands()
        .iter()
        .find(|operand| operand.selection() == (first, 1) && operand.registers() == (first..end))?;
    let LinearOp::PureCall {
        dst_start, site, ..
    } = &row[operand.producer()]
    else {
        return None;
    };
    let [output] = site.outputs() else {
        return None;
    };
    (*dst_start == start && site.inputs().is_empty() && output.value_type() == ty)
        .then(|| IntegerInput::NullaryResult(site.owner().index()))
}

/// Prove that a nullary scalar-ABI call can publish one immutable Integer
/// vector without evaluating the body. Only literal construction and a
/// single result store are admitted, and each cell must fit the ABI.
pub fn constant_integer_result(owner: &SolvePureCallOwner) -> Option<Arc<[i64]>> {
    let [output] = owner.outputs() else {
        return None;
    };
    if !owner.inputs().is_empty()
        || output.kind() != SolvePureCallOutputKind::Result
        || !super::is_integer_vector(output.value_type())
    {
        return None;
    }
    let body = owner.body();
    let (last, constructors) = body.operations().split_last()?;
    let SolveOperation::Store { slot, source } = *last.operation() else {
        return None;
    };
    if body.slots().get(slot.index())?.storage() != SolveStorageClass::Output
        || constructors.iter().any(|issued| {
            !matches!(
                issued.operation(),
                SolveOperation::Constant { .. } | SolveOperation::ConstructAggregate { .. }
            )
        })
    {
        return None;
    }
    let values = super::vectors::prove(body, &[])
        .get_mut(source.index())?
        .take()?;
    // The scalar call ABI transports these cells as Binary64 words.
    values
        .iter()
        .all(|&value| value as f64 as i128 == i128::from(value))
        .then_some(values)
}

impl<'table> LiteralCallInputs<'table> {
    /// Enter the primal owner of an exact scalar-row call. Its checked
    /// reaching writes must hold compile-time Integer cells, so loads from
    /// mutable parameter storage and runtime coordinates supply no fact.
    pub fn scalar_call(
        table: &'table SolvePureCallTable,
        row: &'table [LinearOp],
        operation: usize,
    ) -> Option<Self> {
        let LinearOp::PureCall {
            site, input_starts, ..
        } = row.get(operation)?
        else {
            return None;
        };
        let versions = RegisterVersionProgram::derive(row)?;
        ScalarLiteralInputs::read(row, Some(&versions), operation, site, input_starts)
            .enter(table, site)
    }
}

fn literal_vector(
    row: &[LinearOp],
    versions: &RegisterVersionProgram,
    operation: usize,
    start: Reg,
    ty: &SolveValueType,
) -> Option<IntegerVector> {
    let [extent] = ty.dimensions() else {
        return None;
    };
    let SolveScalarType::Integer(domain) = ty.element_type() else {
        return None;
    };
    (0..*extent)
        .map(|index| {
            let value = scalar_literal(row, versions, operation, start.checked_add(index)?)?;
            if value.fract() != 0.0 || !(i64::MIN as f64..-(i64::MIN as f64)).contains(&value) {
                return None;
            }
            let integer = value as i64;
            domain.contains(integer).then_some(integer)
        })
        .collect()
}

fn scalar_literal(
    row: &[LinearOp],
    versions: &RegisterVersionProgram,
    mut operation: usize,
    mut register: Reg,
) -> Option<f64> {
    loop {
        let (producer, _) = versions.operations().get(operation)?.source(register)?;
        match row[producer] {
            LinearOp::Const { value, .. } => return Some(value),
            LinearOp::Move { src, .. } => {
                operation = producer;
                register = src;
            }
            _ => return None,
        }
    }
}
