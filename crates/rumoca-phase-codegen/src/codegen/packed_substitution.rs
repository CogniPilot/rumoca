use rumoca_phase_solve::packed_substitution::PackedHostLeaf;

use crate::CodegenError;

/// The issued plan and private output facts shared by host templates.
pub(super) fn leaf_view(plan: &PackedHostLeaf) -> Result<serde_json::Value, CodegenError> {
    let private_result_rows = match plan {
        PackedHostLeaf::SymmetricProduct(product) if product.requires_private_buffer() => {
            Some(product.rows())
        }
        _ => None,
    };
    let kernel =
        serde_json::to_value(plan).map_err(|error| CodegenError::template(error.to_string()))?;
    Ok(serde_json::json!({
        "kernel": kernel,
        "inputs": plan.inputs(),
        "private_result_rows": private_result_rows,
        "private_result_entry": plan.accepts_private_result(),
        "rank_private_work": matches!(plan, PackedHostLeaf::RankOneUpdate(_)),
        "rank_result": matches!(plan, PackedHostLeaf::PanelCholesky(_) | PackedHostLeaf::RankOneUpdate(_))
    }))
}
