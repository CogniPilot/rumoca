use rumoca_phase_solve::packed_substitution::{
    GuardedUnilateralPrefix, PackedHostLeaf, PackedSubstitutionHostPlan,
};

use crate::CodegenError;

/// Render the checked host plan. The template only emits the issued rows.
pub fn render_packed_substitution(
    plan: &PackedSubstitutionHostPlan,
) -> Result<String, CodegenError> {
    render_named(plan, "rmc_packed_substitution")
}

fn render_named(plan: &PackedSubstitutionHostPlan, name: &str) -> Result<String, CodegenError> {
    render(include_str!("packed_substitution.c.jinja"), plan, name)
}

pub(super) fn render_leaf(
    plan: &PackedHostLeaf,
    symbol: &str,
) -> Result<serde_json::Value, CodegenError> {
    let (name, source, private_result_rows) = match plan {
        PackedHostLeaf::Substitution(substitution) => {
            let name = format!("rmc_packed_substitution_{symbol}");
            let source = render_named(substitution, &name)?;
            (name, source, None)
        }
        PackedHostLeaf::SymmetricProduct(product) => {
            let name = format!("rmc_packed_symmetric_product_{symbol}");
            let source = render(
                include_str!("packed_symmetric_product.c.jinja"),
                product,
                &name,
            )?;
            (
                name,
                source,
                product.requires_private_buffer().then_some(product.rows()),
            )
        }
        PackedHostLeaf::BlockedCholesky(solve) => {
            let name = format!("rmc_blocked_cholesky_{symbol}");
            let source = render(include_str!("blocked_cholesky.c.jinja"), solve, &name)?;
            (name, source, None)
        }
        PackedHostLeaf::PanelCholesky(factor) => {
            let name = format!("rmc_panel_cholesky_{symbol}");
            let source = render(include_str!("panel_cholesky.c.jinja"), factor, &name)?;
            (name, source, None)
        }
        PackedHostLeaf::RankOneUpdate(update) => {
            let name = format!("rmc_rank_update_{symbol}");
            let source = render(include_str!("rank_update.c.jinja"), update, &name)?;
            (name, source, None)
        }
    };
    Ok(serde_json::json!({
        "name": name,
        "source": source,
        "inputs": plan.inputs(),
        "private_result_rows": private_result_rows,
        "private_result_entry": plan.accepts_private_result(),
        "rank_result": matches!(plan, PackedHostLeaf::PanelCholesky(_) | PackedHostLeaf::RankOneUpdate(_))
    }))
}

pub(super) fn render_unilateral_prefix(
    plan: &GuardedUnilateralPrefix,
    owner: usize,
) -> Result<serde_json::Value, CodegenError> {
    let name = format!("rmc_unilateral_prefix_{owner}");
    let source = render(include_str!("unilateral_prefix.c.jinja"), plan, &name)?;
    Ok(serde_json::json!({ "name": name, "source": source }))
}

fn render(
    template: &str,
    plan: &impl serde::Serialize,
    name: &str,
) -> Result<String, CodegenError> {
    let mut env = minijinja::Environment::new();
    env.add_template(
        "ordered_arithmetic",
        include_str!("ordered_arithmetic.c.jinja"),
    )?;
    env.add_template("packed_kernel", template)?;
    Ok(env
        .get_template("packed_kernel")?
        .render(minijinja::context! { plan, name })?)
}
