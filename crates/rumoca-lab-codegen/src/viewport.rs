// SPDX-License-Identifier: Apache-2.0
//! Bind the standalone mesh viewport and the auxiliary passes of the scene rasterizer.
use crate::{
    Outputs, materials,
    models::{MATERIAL_PLAN, SHADERS_DIR, compile, material},
};
use anyhow::{Context, Result};
use rumoca_compile::Session;
use std::fmt::Write;

pub(crate) fn render(
    session: &mut Session,
    outputs: &Outputs,
    wgsl: &str,
    stages: &mut minijinja::Environment<'_>,
) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode shader target")?;
    let vertex = compile(session, "Rumoca.Rendering.ViewportVertex", wgsl)?;
    let class = "Rumoca.Rendering.RasterMaterial.RasterRadiance";
    let (plan, inputs, fields) = material(session, class, path)?;
    let radiance = materials::emit(&plan, "earthRasterRadiance", &inputs, &fields, true)?;
    stages.set_undefined_behavior(minijinja::UndefinedBehavior::Strict);
    let shader = stages.render_str(
        include_str!("../targets/material/ViewportBindings.wgsl.jinja"),
        minijinja::context! { vertex, radiance },
    )?;
    outputs.write(&format!("{SHADERS_DIR}/viewport-vertex.wgsl"), shader)?;

    let mut kernels = String::new();
    for name in [
        "ProjectPoint",
        "ShadowCoverage",
        "DiagnosticInk",
        "MipCorner",
    ] {
        let class = format!("Rumoca.Rendering.ViewportSample.{name}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        writeln!(
            kernels,
            "{}",
            materials::emit(&plan, name, &inputs, &fields, true)?
        )?;
    }
    let passes = stages.render_str(
        include_str!("../targets/material/ViewportPasses.wgsl.jinja"),
        minijinja::context! { kernels },
    )?;
    stages.add_global("viewportPasses", passes);
    Ok(())
}
