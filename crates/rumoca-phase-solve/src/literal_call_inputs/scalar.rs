//! Bridge model row literals to the compact typed invocation.

use std::collections::BTreeMap;

use rumoca_ir_solve::{
    LinearOp, Reg, RegisterVersionProgram, SolvePureCallSite, SolveScalarType, SolveValueType,
};

use super::{IntegerVector, LiteralCallInputs, SolvePureCallTable};

/// The exact literal vector operands of a scalar call. A call with no
/// imported vectors can still reach literals constructed inside its body.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub struct ScalarLiteralInputs {
    owner: u32,
    outputs: usize,
    values: Vec<(usize, IntegerVector)>,
}

impl ScalarLiteralInputs {
    pub fn output_count(&self) -> usize {
        self.outputs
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
                    let literal = literal_vector(row, versions, operation, start, ty)?;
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
        for (index, table) in &self.values {
            scope.inputs[*index] = Some(table.clone());
        }
        Some(scope)
    }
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
