//! Bind compiled Modelica material functions to Three.js attributes, uniforms and draw stages.
//! This build dependency has no browser runtime or dependency on the simulator.
mod pipeline;
mod stage;

pub use pipeline::{bind_instances, bind_waterline, depth_image, ocean_dome, terrain_programs};
pub use stage::{
    basin_preview, bind_material, bind_preview, city_preview, coastal_stages, harbor_materials,
    ocean_tiles, submerged_lamp, survey_preview, training_preview,
};

use anyhow::{Context, Result};
use std::fmt::Write;

const STAGE: &str = include_str!("../templates/stage.jinja");

// The remaining WebGL bindings are also the migration inventory checked by Lab.
// Removing an entry from here prevents the old file from coming back unnoticed.
macro_rules! legacy_bindings {
    ($($vis:vis $key:ident => $file:literal),+ $(,)?) => {
        $($vis const $key: &str = include_str!(concat!("../templates/", $file));)+

        pub fn is_template(path: &str) -> bool {
            matches!(path, "stage.jinja" $(| $file)+)
        }
    };
}

legacy_bindings! {
    pub MARINE_FINISH => "marine-finish.glsl.jinja",
    pub OCEAN_FINISH => "ocean-finish.jinja",
    pub OCEAN_GRID => "ocean-grid.jinja",
    pub STOCK_FINISH => "stock-finish.mjs.jinja",
}

/// Bind the packed point-source catalog for both the ocean and terrestrial domes.
pub fn bind_catalog(env: &mut minijinja::Environment<'_>) -> Result<()> {
    let catalog = env.render_str(STAGE, minijinja::context!(part => "catalog"))?;
    env.add_global("Astronomy", catalog);
    Ok(())
}

/// Share the same filtered atlas sample across the sky, water and reflections.
pub fn sky_lookup(env: &minijinja::Environment<'_>) -> Result<String> {
    Ok(env.render_str(STAGE, minijinja::context!(part => "sky-lookup"))?)
}

/// Render a complete stage using the caller's compiled material functions.
pub fn render(env: &minijinja::Environment<'_>, name: &str) -> Result<String> {
    let part = match name {
        "moving-materials.mjs" => "studio",
        "PlanetView.glsl" => "column",
        "CloudView.glsl" => "cloud",
        _ => anyhow::bail!("Unknown Three.js stage {name}"),
    };
    env.render_str(STAGE, minijinja::context!(part))
        .with_context(|| format!("binding {name}"))
}

pub fn optical_flow(
    env: &minijinja::Environment<'_>,
    sensor: &std::collections::BTreeMap<&str, String>,
    patch: i64,
    search: i64,
) -> Result<String> {
    Ok(env.render_str(
        STAGE,
        minijinja::context!(part => "correlation", sensor, patch, search),
    )?)
}

pub fn emit_stages(env: &mut minijinja::Environment<'_>, glsl: &mut String) -> Result<()> {
    env.set_undefined_behavior(minijinja::UndefinedBehavior::Strict);
    let depth = env.render_str(STAGE, minijinja::context!(part => "volume-depth"))?;
    env.add_global("volumeDepth", depth);
    pipeline::emit(env, glsl)?;
    let fragment = env.render_str(STAGE, minijinja::context!(part => "surface"))?;
    writeln!(
        glsl,
        "export const SurfaceFragmentStage = {};",
        serde_json::to_string(&fragment)?
    )?;
    for name in ["Flow", "WaterSurface", "WaterSpray"] {
        for (kind, vertex) in [("Vertex", true), ("Fragment", false)] {
            let inputs = match name {
                "WaterSurface" | "WaterSpray" => {
                    minijinja::context!(vertex, part => "field", webgl => true, spray => name == "WaterSpray")
                }
                _ => minijinja::context!(vertex, part => "flow"),
            };
            let stage = env
                .render_str(STAGE, inputs)
                .with_context(|| format!("binding {name} {kind}"))?;
            writeln!(
                glsl,
                "export const {name}{kind}Stage = {};",
                serde_json::to_string(&stage)?
            )?;
        }
    }
    Ok(())
}
