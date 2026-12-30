// SPDX-License-Identifier: Apache-2.0
//! Compile the shared training cues and bind the independently packaged policy evaluator.
use crate::{
    Outputs, materials,
    models::{MATERIAL_PLAN, material},
};
use anyhow::{Context, Result};
use rumoca_compile::Session;

pub(super) fn generate(
    session: &mut Session,
    outputs: &Outputs,
    stages: &mut minijinja::Environment<'_>,
    out: &mut String,
) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode material plan")?;
    for name in [
        "FleetSurface",
        "SwellVertex",
        "SwellPixel",
        "SwellGrid",
        "PoseColumn",
    ] {
        let class = format!("Rumoca.Rendering.TrainingView.{name}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        let symbol = format!("ev{name}");
        let code = materials::emit(&plan, &symbol, &inputs, &fields, false)?;
        rumoca_adapter_threejs::bind_preview(stages, &symbol, &inputs, &fields, code)?;
    }
    for (model, binding) in [
        ("SwellVector", "swellVector"),
        ("SwellLayout", "swellLayout"),
        ("SwellNode", "swellNode"),
        ("DecisionReturn", "decisionReturn"),
    ] {
        let class = format!("Rumoca.Rendering.TrainingView.{model}");
        crate::water_ops::control(session, path, out, &class, binding, true)?;
    }
    rumoca_adapter_threejs::training_preview(stages, out)?;
    out.push_str(include_str!(
        "../../targets/material/diver-dispatch.wgsl.jinja"
    ));
    Ok(())
}
