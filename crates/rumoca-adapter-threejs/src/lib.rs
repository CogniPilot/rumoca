//! Bind compiled Modelica material functions to Three.js attributes, uniforms and draw stages.
//! This build dependency has no browser runtime or dependency on the simulator.
mod pipeline;
mod stage;

pub use pipeline::{bind_instances, bind_waterline, depth_image, ocean_dome, terrain_programs};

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
    pub BASIN => "basin.glsl.jinja",
    pub CITY_STOCK => "city-stock.mjs.jinja",
    pub COAST_CREST => "coast-crest.glsl.jinja",
    pub COAST_CYCLE => "coast-cycle.glsl.jinja",
    pub COAST_WASH => "coast-wash.glsl.jinja",
    pub FAIR_WEATHER => "fair-weather.glsl.jinja",
    pub FLOW => "flow.glsl.jinja",
    pub HARBOR => "harbor.jinja",
    pub ISLAND => "island.mjs.jinja",
    pub MARINE_FINISH => "marine-finish.glsl.jinja",
    pub MOVING_STOCK => "moving-stock.mjs.jinja",
    pub OCEAN_FINISH => "ocean-finish.jinja",
    pub OCEAN_GRID => "ocean-grid.jinja",
    pub STOCK_FINISH => "stock-finish.mjs.jinja",
    pub SUBMERGED_LAMP => "submerged-lamp.glsl.jinja",
    pub SUBSEA => "subsea.glsl.jinja",
    pub SURFACE_GRID => "surface-grid.glsl.jinja",
    pub SURVEY_INSTRUMENT => "survey-instrument.glsl.jinja",
    pub TRAINING => "training.glsl.jinja",
    PLANET_VIEW => "PlanetView.glsl.jinja",
    CLOUD_VIEW => "CloudView.glsl.jinja",
    SURFACE => "surface.glsl.jinja",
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
    let template = match name {
        "PlanetView.glsl" => PLANET_VIEW,
        "CloudView.glsl" => CLOUD_VIEW,
        _ => anyhow::bail!("Unknown Three.js stage {name}"),
    };
    env.render_str(template, minijinja::context!())
        .with_context(|| format!("binding {name}"))
}

const WEB_STAGES: &[(&str, &str)] = &[
    ("Flow", FLOW),
    ("WaterSurface", STAGE),
    ("WaterSpray", STAGE),
];

pub fn emit_stages(env: &mut minijinja::Environment<'_>, glsl: &mut String) -> Result<()> {
    env.set_undefined_behavior(minijinja::UndefinedBehavior::Strict);
    let depth = env.render_str(STAGE, minijinja::context!(part => "volume-depth"))?;
    env.add_global("volumeDepth", depth);
    pipeline::emit(env, glsl)?;
    let fragment = env.render_str(SURFACE, minijinja::context!())?;
    writeln!(
        glsl,
        "export const SurfaceFragmentStage = {};",
        serde_json::to_string(&fragment)?
    )?;
    for &(name, source) in WEB_STAGES {
        for (kind, vertex) in [("Vertex", true), ("Fragment", false)] {
            let inputs = match name {
                "WaterSurface" | "WaterSpray" => {
                    minijinja::context!(vertex, part => "field", webgl => true, spray => name == "WaterSpray")
                }
                _ => minijinja::context!(vertex),
            };
            let stage = env
                .render_str(source, inputs)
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

pub fn bind_material(
    stages: &mut minijinja::Environment<'_>,
    glsl: &mut String,
    model: &'static str,
    inputs: &str,
    outputs: &str,
    function: String,
) -> Result<()> {
    stage::bind(stages, glsl, model, inputs, outputs, &function)
        .with_context(|| format!("binding material {model}"))?;
    if model == "CloudInterval" {
        writeln!(
            glsl,
            "export const {model} = {};",
            serde_json::to_string(&function)?
        )?;
    }
    stages.add_global(model, function);
    Ok(())
}
