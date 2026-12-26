use rumoca_phase_solve::packed_substitution::{PackedFmaGather, PackedHostLeaf};

use crate::CodegenError;

/// The issued plan and private output facts shared by host templates.
pub(super) fn leaf_view(plan: &PackedHostLeaf) -> Result<serde_json::Value, CodegenError> {
    let private_result_rows = match plan {
        PackedHostLeaf::SymmetricProduct(product) if product.requires_private_buffer() => {
            Some(product.rows())
        }
        _ => None,
    };
    let sweep = match plan {
        PackedHostLeaf::LoopProgram(program) => program.cooperative_sweep(),
        _ => None,
    };
    let kernel =
        serde_json::to_value(plan).map_err(|error| CodegenError::template(error.to_string()))?;
    Ok(serde_json::json!({
        "kernel": kernel,
        "sweep":sweep,
        "inputs": plan.inputs(),
        "private_result_rows": private_result_rows,
        "private_result_entry": plan.accepts_private_result(),
        "rank_private_work": matches!(plan, PackedHostLeaf::RankOneUpdate(_)),
        "rank_result": matches!(plan, PackedHostLeaf::PanelCholesky(_) | PackedHostLeaf::RankOneUpdate(_))
    }))
}

/// Provide straight-line rows when the complete checked gather fits the budget.
pub(super) fn device_gather_view(
    plan: &PackedFmaGather,
    max_operations: usize,
) -> Result<serde_json::Value, CodegenError> {
    let expanded_cost = plan.rows().map(|terms| 1 + terms.count()).sum::<usize>();
    let mut view =
        serde_json::to_value(plan).map_err(|error| CodegenError::template(error.to_string()))?;
    if expanded_cost <= max_operations {
        let rows: Vec<Vec<_>> = plan.rows().map(|terms| terms.collect()).collect();
        view["rows"] = serde_json::to_value(rows)
            .map_err(|error| CodegenError::template(error.to_string()))?;
    }
    Ok(view)
}
