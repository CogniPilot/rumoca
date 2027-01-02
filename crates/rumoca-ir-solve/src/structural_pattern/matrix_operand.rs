//! Matrix operand zero-version facts and their constructor-owned sparsity.

use super::*;

/// Zero facts of the exact ordered operand program. A later destination
/// write invalidates its previous value. This never infers zero from a run
/// time input or from caller-supplied sparsity metadata.
pub(crate) fn final_exact_zero_registers<'a>(
    ops: impl Iterator<Item = &'a LinearOp>,
) -> BTreeSet<Reg> {
    let mut zeros = BTreeSet::new();
    for op in ops {
        match op {
            LinearOp::Const { dst, value } => {
                if *value == 0.0 {
                    zeros.insert(*dst);
                } else {
                    zeros.remove(dst);
                }
            }
            LinearOp::Move { dst, src } => {
                if zeros.contains(src) {
                    zeros.insert(*dst);
                } else {
                    zeros.remove(dst);
                }
            }
            _ => {
                if let Some(dst) = op.dst_register() {
                    let count = op.dst_register_count();
                    let overwritten = zeros
                        .range(dst..)
                        .copied()
                        .take_while(|reg| ((*reg - dst) as usize) < count)
                        .collect::<Vec<_>>();
                    for reg in overwritten {
                        zeros.remove(&reg);
                    }
                }
            }
        }
    }
    zeros
}

impl StructuralPattern {
    /// Derive matrix-operand sparsity from the actual setup program, never
    /// from a serialized pattern. Full is constant-space for compact/unknown
    /// operand operations. Only choose an explicit sparse relation when the
    /// program itself already supplies at least half of all cells as exact
    /// final literal zero definitions, so enumeration is bounded by source
    /// program size rather than by the cardinality of a compact operator.
    pub fn derive_matrix_operand<'a>(
        rows: usize,
        columns: usize,
        start: Reg,
        ops: impl Iterator<Item = &'a LinearOp>,
        span: Span,
    ) -> Result<Self, StructuralPatternError> {
        let provenance = PatternProvenance::derived(PatternDerivation::TensorOperand, span)?;
        let count = rows
            .checked_mul(columns)
            .ok_or(StructuralPatternError::DimensionOverflow)?;
        let zero_offsets: BTreeSet<usize> = final_exact_zero_registers(ops)
            .into_iter()
            .filter_map(|reg| reg.checked_sub(start).map(|offset| offset as usize))
            .filter(|&offset| offset < count)
            .collect();
        if zero_offsets.is_empty() || zero_offsets.len() < count.div_ceil(2) {
            return Self::full(rows, columns, provenance);
        }
        let dependencies = (0..rows)
            .map(|row| {
                (0..columns)
                    .filter(|&column| !zero_offsets.contains(&(row * columns + column)))
                    .collect()
            })
            .collect::<Vec<Vec<usize>>>();
        Self::from_checked_row_dependencies(rows, columns, &dependencies, provenance)
    }
}
