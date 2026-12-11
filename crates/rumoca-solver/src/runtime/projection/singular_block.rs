//! The named refusal for a singular algebraic sensitivity block.

use super::ImplicitProjectionModel;
use rumoca_ir_solve as solve;

/// The unknowns and residual rows of a singular algebraic sensitivity block,
/// named, so the error points at the model's own equations: a block singular
/// in value though matching proved it regular means the model's index may be
/// higher than structural analysis found.
pub(super) fn singular_block_reason<M: ImplicitProjectionModel>(
    model: &M,
    block: &solve::AlgebraicProjectionBlock,
) -> String {
    const SHOWN: usize = 8;
    let mut unknowns = block
        .y_indices
        .iter()
        .take(SHOWN)
        .map(|&index| {
            model
                .variable_name_for_y_index(index)
                .unwrap_or_else(|| format!("y[{index}]"))
        })
        .collect::<Vec<_>>();
    if block.y_indices.len() > SHOWN {
        unknowns.push(format!("and {} more", block.y_indices.len() - SHOWN));
    }
    let mut rows = block
        .rows
        .iter()
        .take(SHOWN)
        .map(usize::to_string)
        .collect::<Vec<_>>();
    if block.rows.len() > SHOWN {
        rows.push(format!("and {} more", block.rows.len() - SHOWN));
    }
    format!(
        "algebraic projection sensitivity matrix is singular: the block over {} from residual rows {} is \
         singular in value although matching found it regular, so the model's index may be higher than \
         structural analysis found",
        unknowns.join(", "),
        rows.join(", ")
    )
}
