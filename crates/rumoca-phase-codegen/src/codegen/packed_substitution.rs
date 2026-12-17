use rumoca_phase_solve::packed_substitution::PackedSubstitutionHostPlan;

use crate::CodegenError;

/// Render the checked host plan. The template only emits the issued rows.
pub fn render_packed_substitution(
    plan: &PackedSubstitutionHostPlan,
) -> Result<String, CodegenError> {
    render_named(plan, "rmc_packed_substitution")
}

pub(super) fn render_named(
    plan: &PackedSubstitutionHostPlan,
    name: &str,
) -> Result<String, CodegenError> {
    let mut env = minijinja::Environment::new();
    env.add_template(
        "packed_substitution",
        include_str!("packed_substitution.c.jinja"),
    )?;
    Ok(env
        .get_template("packed_substitution")?
        .render(minijinja::context! { plan, name })?)
}
