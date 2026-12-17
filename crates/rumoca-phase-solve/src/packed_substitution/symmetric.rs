//! Verify the ordered product of a packed lower triangle and a dense vector.

use rumoca_ir_solve::{
    CompactPatternLayout, MAX_UNROLLED_OPERATIONS, MAX_UNROLLED_PASSES,
    SolveBinaryOperator as Binary, SolveDeviceArithmetic, SolveRealFormat, SolveScalarType,
    SolveTargetProfile, SolveValueType,
};
use serde::Serialize;

use crate::literal_call_inputs::LiteralCallInputs;

use super::expression::{Expressions, Value};
use super::{PackedSubstitutionRefusal as Refusal, Trace, checked_result, index_input};

/// The exact entered owner computes the symmetric product with this layout.
pub struct PackedSymmetricProduct<'proof, 'source> {
    invocation: &'proof LiteralCallInputs<'source>,
    layout: CompactPatternLayout,
}

#[derive(Debug, Serialize)]
pub struct PackedSymmetricHostPlan {
    offsets: Vec<usize>,
    columns: Vec<usize>,
    rows: usize,
}

impl PackedSymmetricHostPlan {
    pub const fn rows(&self) -> usize {
        self.rows
    }
}

impl<'proof, 'source> PackedSymmetricProduct<'proof, 'source> {
    pub fn prove(invocation: &'proof LiteralCallInputs<'source>) -> Result<Self, Refusal> {
        let layout = invocation.packed_layout(2, 1).ok_or(Refusal::Layout)?;
        if !(0..layout.rows()).all(|row| layout.row(row).1.last() == Some(&row)) {
            return Err(Refusal::Layout);
        }
        let (owner, body) = invocation.site();
        let table = invocation.call_table();
        let definition = table.owner(owner).ok_or(Refusal::Interface)?;
        if !std::ptr::eq(definition.body(), body)
            || !interface(definition.inputs(), &layout)
            || !definition
                .outputs()
                .first()
                .is_some_and(|output| output.value_type() == &definition.inputs()[3])
            || !body.assigned_state_types().is_empty()
            || body.runtime_tensor_count() != 0
        {
            return Err(Refusal::Interface);
        }
        let mut trace = Trace::new(table, 250_000);
        let values = vec![
            trace.expressions.real_inputs(0, layout.len()),
            index_input(invocation, 1, &mut trace.expressions).ok_or(Refusal::Layout)?,
            index_input(invocation, 2, &mut trace.expressions).ok_or(Refusal::Layout)?,
            trace.expressions.real_inputs(3, layout.rows()),
        ];
        let expected = ordered_product(&layout, &values[0], &values[3], &mut trace.expressions)
            .ok_or(Refusal::Result)?;
        let actual = trace
            .owner(owner, values, Vec::new())
            .ok_or(Refusal::Trace {
                operation: trace.first_refusal,
            })?;
        if !checked_result(
            definition.outputs(),
            &actual.values,
            &expected,
            &trace.expressions,
        ) {
            return Err(Refusal::Result);
        }
        Ok(Self { invocation, layout })
    }

    pub fn invocation(&self) -> &'proof LiteralCallInputs<'source> {
        self.invocation
    }

    pub fn layout(&self) -> &CompactPatternLayout {
        &self.layout
    }

    pub fn host_plan(&self, target: &SolveTargetProfile) -> Option<PackedSymmetricHostPlan> {
        if target.device_arithmetic() != SolveDeviceArithmetic::Portable {
            return None;
        }
        let mut offsets = Vec::with_capacity(self.layout.rows() + 1);
        let mut columns = Vec::with_capacity(self.layout.len());
        offsets.push(0);
        for row in 0..self.layout.rows() {
            let (entries, row_columns) = self.layout.row(row);
            offsets.push(entries.end);
            columns.extend_from_slice(row_columns);
        }
        Some(PackedSymmetricHostPlan {
            offsets,
            columns,
            rows: self.layout.rows(),
        })
    }
}

fn interface(inputs: &[SolveValueType], layout: &CompactPatternLayout) -> bool {
    let [matrix, columns, ends, vector] = inputs else {
        return false;
    };
    let real = SolveScalarType::Real {
        format: SolveRealFormat::Binary64,
    };
    layout.rows() <= MAX_UNROLLED_PASSES
        && layout.len() <= MAX_UNROLLED_OPERATIONS
        && [matrix, columns]
            .into_iter()
            .all(|ty| ty.dimensions() == [layout.len() as u32])
        && [ends, vector]
            .into_iter()
            .all(|ty| ty.dimensions() == [layout.rows() as u32])
        && [matrix, vector]
            .into_iter()
            .all(|ty| ty.element_type() == real)
        && [columns, ends]
            .into_iter()
            .all(|ty| matches!(ty.element_type(), SolveScalarType::Integer(_)))
}

fn ordered_product(
    layout: &CompactPatternLayout,
    matrix: &Value,
    vector: &Value,
    expressions: &mut Expressions,
) -> Option<Value> {
    let mut result = Vec::with_capacity(layout.rows());
    for row in 0..layout.rows() {
        let (entries, columns) = layout.row(row);
        let diagonal = entries.end - 1;
        let mut sum = expressions.real_binary(Binary::Multiply, matrix[diagonal], vector[row])?;
        for (entry, &column) in (entries.start..diagonal)
            .zip(&columns[..columns.len() - 1])
            .rev()
        {
            let lower = expressions.real_binary(Binary::Multiply, matrix[entry], vector[column])?;
            sum = expressions.real_binary(Binary::Add, sum, lower)?;
            let upper = expressions.real_binary(Binary::Multiply, matrix[entry], vector[row])?;
            result[column] = expressions.real_binary(Binary::Add, result[column], upper)?;
        }
        result.push(sum);
    }
    Some(result)
}
