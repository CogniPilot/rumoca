//! Compile the Modelica display list operations for every device adapter.
use crate::{
    Host, Outputs, materials,
    models::{MATERIAL_PLAN, SHADERS_DIR, compile},
};
use anyhow::{Context, Result};
use rumoca_compile::Session;
use std::fmt::Write;

const OPERATIONS: &[(&str, &str, &str)] = &[
    (
        "StrokeVertex",
        "x0 y0 x1 y1 left top right bottom thickness cornerX cornerY pixelsX pixelsY",
        "x y",
    ),
    ("StrokeAlpha", "x0 y0 x1 y1 x y thickness opacity", "alpha"),
    (
        "TileVertex",
        "u v width height cornerX cornerY cosine sine",
        "x y",
    ),
    (
        "ChartTint",
        "r g b shadeR shadeG shadeB amount",
        "red green blue",
    ),
    ("CameraTint", "r g b gain contrast", "red green blue"),
    ("StraightColor", "r g b a", "red green blue alpha"),
    (
        "MipColor",
        "r0 g0 b0 a0 r1 g1 b1 a1 r2 g2 b2 a2 r3 g3 b3 a3",
        "red green blue alpha",
    ),
];

pub(crate) fn render(session: &mut Session, outputs: &Outputs) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode shader target")?;
    let mut kernels = String::new();
    for &(name, inputs, fields) in OPERATIONS {
        let class = format!("Rumoca.Rendering.DisplayPaint.{name}");
        let plan = serde_json::from_str(&compile(session, &class, path)?)?;
        writeln!(
            kernels,
            "{}",
            materials::emit(&plan, name, inputs, fields, true)?
        )?;
    }
    let shader = minijinja::Environment::new().render_str(
        include_str!("../targets/material/display.wgsl.jinja"),
        minijinja::context! { kernels },
    )?;
    if outputs.includes(Host::View) {
        outputs.write("crates/rumoca-lab/src/deck/generated/display.wgsl", &shader)?;
    }
    if outputs.includes(Host::WebGpu) {
        outputs.write(&format!("{SHADERS_DIR}/DisplayBindings.wgsl"), &shader)?;
    }
    Ok(())
}
