//! Bridge model row literals to the compact typed invocation.

use std::collections::BTreeMap;

use rumoca_ir_solve::{
    LinearOp, Reg, RegisterVersionProgram, SolvePureCallSite, SolveScalarType, SolveValueType,
};

use super::{IntegerVector, LiteralCallInputs, SolvePureCallTable};

/// A scalar call's exact literal vector operands. This key can also be read
/// from a projected scalar row when selecting an already verified entry.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub struct ScalarLiteralInputs {
    owner: u32,
    outputs: usize,
    values: Vec<Option<IntegerVector>>,
}

impl ScalarLiteralInputs {
    pub fn output_count(&self) -> usize {
        self.outputs
    }

    pub fn in_program(row: &[LinearOp]) -> BTreeMap<usize, Self> {
        let mut candidates = row
            .iter()
            .enumerate()
            .filter_map(|(position, op)| {
                let LinearOp::PureCall {
                    site, input_starts, ..
                } = op
                else {
                    return None;
                };
                let has_vector = site.inputs().iter().any(|ty| {
                    matches!(ty.element_type(), SolveScalarType::Integer(_))
                        && ty.dimensions().len() == 1
                });
                has_vector.then_some((position, site, input_starts.as_ref()))
            })
            .peekable();
        if candidates.peek().is_none() {
            return BTreeMap::new();
        }
        let Some(versions) = RegisterVersionProgram::derive(row) else {
            return BTreeMap::new();
        };
        candidates
            .filter_map(|(position, site, starts)| {
                let key = Self::read(row, &versions, position, site, starts);
                key.values
                    .iter()
                    .any(Option::is_some)
                    .then_some((position, key))
            })
            .collect()
    }

    fn read(
        row: &[LinearOp],
        versions: &RegisterVersionProgram,
        operation: usize,
        site: &SolvePureCallSite,
        starts: &[Reg],
    ) -> Self {
        Self {
            owner: site.owner().index(),
            outputs: site.outputs().len(),
            values: starts
                .iter()
                .zip(site.inputs())
                .map(|(&start, ty)| literal_vector(row, versions, operation, start, ty))
                .collect(),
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
        scope.inputs.clone_from(&self.values);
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
        ScalarLiteralInputs::read(row, &versions, operation, site, input_starts).enter(table, site)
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
