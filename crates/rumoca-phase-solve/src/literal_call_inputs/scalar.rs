//! Bridge model row literals to the compact typed invocation.

use rumoca_ir_solve::{LinearOp, Reg, RegisterVersionProgram, SolveScalarType, SolveValueType};

use super::{IntegerVector, LiteralCallInputs, SolvePureCallTable};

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
        if !table.matches_site(site) {
            return None;
        }
        let versions = RegisterVersionProgram::derive(row)?;
        let mut scope = Self::entry(table, site.owner())?;
        for ((binding, &start), ty) in scope.inputs.iter_mut().zip(input_starts).zip(site.inputs())
        {
            *binding = literal_vector(row, &versions, operation, start, ty);
        }
        Some(scope)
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
