//! Checked scalar kernels for the terrestrial, cloud and orbital resource adapters.
use crate::{
    Outputs, materials,
    models::{MATERIAL_PLAN, SHADERS_DIR, material},
};
use anyhow::{Context, Result, bail};
use rumoca_compile::Session;
use std::fmt::Write;

mod coast;
mod surface;
mod training;

const PLANET: &[&str] = &[
    "ViewRay",
    "Position",
    "ShellRay",
    "Location",
    "ShellPlan",
    "Interval",
    "Transport",
];

const VOLUME: &[&str] = &["CloudProfile", "Moisture"];

const CLOUDS: &[&str] = &[
    "NoiseSite",
    "Slabs",
    "CloudBand",
    "Warp",
    "Curl",
    "VaporMix",
    "Erode",
    "KeyLight",
    "LightTap",
    "Span",
    "CloudMarch",
    "CloudStep",
    "CloudLighting",
    "Jitter",
    "SampleDepth",
    "Over",
    "DeckTap",
    "ShadowProbe",
    "Shaft",
    "RayTap",
];

const ATLAS: &[&str] = &["ShadowCapture", "ShadowLookup"];

const STARS: &[&str] = &[
    "StarCell",
    "StarFrame",
    "StarFootprint",
    "StarRadiance",
    "StarMap",
    "StarColor",
    "PlanetHue",
];

const SKY: &[&str] = &["SkyAlignment", "VeilPoint", "SkyRadiance"];

const DOME: &[&str] = &["DomeRay", "DomePixel", "ReflectionRay", "ReflectionColor"];

const LAYER: &[&str] = &["LayerSample", "DisplayLayer"];

const OPTICS: &[&str] = &[
    "GlareGate",
    "LampColor",
    "VolumeRay",
    "FlowTap",
    "LightFootprint",
    "LampRadiance",
    "LensPoint",
    "SightLine",
    "Glow",
];

const AERIAL: &[&str] = &["AerialColor"];

pub(crate) fn kernels(session: &mut Session, outputs: &Outputs, file: &str) -> Result<String> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode shader target")?;
    let groups: &[(&str, &[&str])] = match file {
        "EarthView.wgsl" => &[
            ("EarthAtmosphere", CLOUDS),
            ("EarthOptics", STARS),
            ("EarthOptics", SKY),
            ("OceanDome", &["DomeStars"]),
            ("EarthOptics", OPTICS),
            ("Volume", &["FlowMode", "SegmentPlan"]),
            ("EarthOptics", AERIAL),
        ],
        "Flow.glsl" => &[
            ("EarthAtmosphere", &["NoiseSite"]),
            ("EarthOptics", &["VolumeRay", "FlowTap"]),
            ("Volume", &["FlowMode", "SegmentPlan", "StraightInk"]),
        ],
        "Astronomy.glsl" => &[("EarthOptics", STARS)],
        "Dome.glsl" => &[("EarthOptics", SKY), ("EarthOptics", DOME)],
        "VolumeDepth.glsl" => &[("ViewSample", &["SurfaceDistance", "VolumeDepth"])],
        "CloudLayer.glsl" => &[("EarthAtmosphere", LAYER)],
        "CloudView.glsl" => &[("EarthAtmosphere", CLOUDS), ("EarthAtmosphere", ATLAS)],
        "PlanetView.glsl" | "planet.wesl" => &[("EarthPlanet", PLANET)],
        "PlanetView.wgsl" => &[("EarthPlanet", PLANET), ("EarthPlanet", VOLUME)],
        _ => bail!("Unknown Earth shader {file}"),
    };
    let mut kernels = String::new();
    if matches!(file, "EarthView.wgsl" | "CloudView.glsl") {
        cloud_limits(session, &mut kernels, file.ends_with(".glsl"))?;
    }
    for &(package, models) in groups {
        for &name in models {
            let class = format!("Rumoca.Rendering.{package}.{name}");
            let (plan, inputs, fields) = material(session, &class, path)?;
            let code = materials::emit(
                &plan,
                &format!("ev{name}"),
                &inputs,
                &fields,
                !file.ends_with(".glsl"),
            )
            .with_context(|| class)?;
            writeln!(kernels, "{code}")?;
        }
    }
    Ok(kernels)
}

pub(crate) fn planet(
    session: &mut Session,
    outputs: &Outputs,
    stages: &minijinja::Environment<'_>,
) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode shader target")?;
    let mut materials = String::new();
    for class in [
        "Rumoca.Rendering.PlanetRay",
        "Rumoca.Atmosphere.Earth.PlanetAir",
        "Rumoca.Rendering.PlanetPixel",
    ] {
        let name = rumoca_core::top_level_last_segment(class);
        let (plan, inputs, fields) = material(session, class, path)?;
        let code = materials::emit(&plan, &format!("earth{name}"), &inputs, &fields, true)?;
        writeln!(materials, "{code}")?;
    }
    let kernels = kernels(session, outputs, "PlanetView.wgsl")?;
    let shader = stages.render_str(
        include_str!("../targets/material/planet.wesl.jinja"),
        minijinja::context!(materials, kernels, orbital_volume => true),
    )?;
    outputs.write(&format!("{SHADERS_DIR}/PlanetView.wgsl"), shader)
}

pub(crate) fn shell_offsets(session: &mut Session, path: &str, out: &mut String) -> Result<()> {
    let class = "Rumoca.Rendering.EarthPlanet.ShellOffsets";
    let (plan, parameters, fields) = material(session, class, path)?;
    let steps = plan["steps"]
        .as_array()
        .context("missing shell equations")?;
    let inputs = materials::slots(&plan, &parameters)?;
    let mut result = materials::slots(&plan, &fields)?;
    writeln!(out, "export function planetShell({}) {{", inputs.join(","))?;
    materials::program(
        out,
        steps,
        inputs,
        class,
        materials::Language::Javascript,
        &mut result,
    )?;
    writeln!(out, "  return [{}];\n}}", result.join(","))?;
    Ok(())
}

pub(crate) fn exposure(session: &mut Session, outputs: &Outputs, out: &mut String) -> Result<()> {
    let class = "Rumoca.Rendering.EarthOptics.Exposure";
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode material plan")?;
    let (plan, parameters, _) = material(session, class, path)?;
    let steps = plan["steps"]
        .as_array()
        .context("missing star exposure equations")?;
    let inputs = materials::slots(&plan, &parameters)?;
    let mut result = materials::slots(&plan, "loadStars haze phaseSeconds")?;
    writeln!(out, "export function starExposure({}) {{", inputs.join(","))?;
    materials::program(
        out,
        steps,
        inputs,
        class,
        materials::Language::Javascript,
        &mut result,
    )?;
    writeln!(
        out,
        "  return {{loadStars:{}>0,haze:{},clock:{}}};\n}}",
        result[0], result[1], result[2]
    )?;
    Ok(())
}

pub(crate) fn sky(
    session: &mut Session,
    outputs: &Outputs,
    stages: &mut minijinja::Environment<'_>,
    out: &mut String,
) -> Result<()> {
    sensor_stages(session, outputs, stages, out)?;
    subsea(session, outputs, stages, out)?;
    survey_instruments(session, outputs, stages, out)?;
    surface::generate(session, outputs, out)?;
    training::generate(session, outputs, stages, out)?;
    coast::generate(session, outputs, stages, out)?;
    for (name, file) in [
        ("flowKernels", "Flow.glsl"),
        ("starKernels", "Astronomy.glsl"),
        ("domeKernels", "Dome.glsl"),
        ("depthKernels", "VolumeDepth.glsl"),
        ("layerKernels", "CloudLayer.glsl"),
    ] {
        stages.add_global(name, kernels(session, outputs, file)?);
    }
    rumoca_adapter_threejs::bind_catalog(stages)?;
    ocean_lookup(session, outputs, stages, out)
}

fn ocean_lookup(
    session: &mut Session,
    outputs: &Outputs,
    env: &mut minijinja::Environment<'_>,
    out: &mut String,
) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode material plan")?;
    for name in [
        "DomeAddress",
        "DomeLookup",
        "DomeSun",
        "DomeStars",
        "AtlasRay",
        "StormTransfer",
        "StormResolve",
    ] {
        let class = format!("Rumoca.Rendering.OceanDome.{name}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        let code = materials::emit(&plan, &format!("earth{name}"), &inputs, &fields, false)?;
        env.add_global(name, code);
    }
    let lookup = rumoca_adapter_threejs::sky_lookup(env)?;
    writeln!(
        out,
        "export const SkyLookup = {};",
        serde_json::to_string(&lookup)?
    )?;
    env.add_global("SkyLookup", lookup);
    Ok(())
}

fn dimensions(session: &mut Session, model: &str, keys: [&str; 3]) -> Result<[i64; 3]> {
    use rumoca_core::{Expression, Literal, VarName};
    let layout = session
        .compile_model_flat_strict_reachable_uncached_with_recovery(model)
        .map_err(anyhow::Error::msg)?;
    let mut result = [0; 3];
    for (key, slot) in keys.into_iter().zip(&mut result) {
        let value = layout
            .variables
            .get(&VarName::new(key))
            .and_then(|v| v.binding.as_ref());
        match value {
            Some(Expression::Literal {
                value: Literal::Integer(n),
                ..
            }) if *n > 0 => *slot = *n,
            _ => bail!("Expected a positive integer in {model}.{key}"),
        }
    }
    Ok(result)
}

fn cloud_limits(session: &mut Session, out: &mut String, glsl: bool) -> Result<()> {
    // Loop bounds must be constant expressions for GPU compilers to unroll the light rays.
    let counts = dimensions(
        session,
        "Rumoca.Rendering.EarthAtmosphere.CloudBudget",
        ["maxSteps", "directCapacity", "skyCapacity"],
    )?;
    let names = ["EV_CLOUD_STEPS", "EV_DIRECT_CAPACITY", "EV_SKY_CAPACITY"];
    for (name, count) in names.into_iter().zip(counts) {
        if glsl {
            writeln!(out, "const int {name} = {count};")?;
        } else {
            writeln!(out, "const {name} = {count}u;")?;
        }
    }
    Ok(())
}

fn sensor_stages(
    session: &mut Session,
    outputs: &Outputs,
    stages: &minijinja::Environment<'_>,
    out: &mut String,
) -> Result<()> {
    let [grid, patch, search] = dimensions(
        session,
        "Rumoca.Rendering.FrameSensor.Layout",
        ["grid", "patch", "search"],
    )?;
    writeln!(out, "export const flowGrid = {grid};")?;
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode material plan")?;
    let mut sensor = std::collections::BTreeMap::new();
    for name in [
        "DepthPixel",
        "Tile",
        "Tap",
        "Luminance",
        "TextureContrast",
        "TextureGate",
        "Mismatch",
        "Match",
        "Estimate",
    ] {
        let class = format!("Rumoca.Rendering.FrameSensor.{name}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        let source = materials::emit(&plan, &format!("sensor{name}"), &inputs, &fields, false)?;
        sensor.insert(name, source);
    }
    let depth = rumoca_adapter_threejs::depth_image(stages, &sensor["DepthPixel"])?;
    let flow = stages.render_str(
        rumoca_adapter_threejs::FLOW,
        minijinja::context!(sensor, patch, search),
    )?;
    for (name, source) in [("CameraDepthStage", depth), ("OpticalFlowStage", flow)] {
        writeln!(
            out,
            "export const {name} = {};",
            serde_json::to_string(&source)?
        )?;
    }
    Ok(())
}

fn subsea(
    session: &mut Session,
    outputs: &Outputs,
    stages: &mut minijinja::Environment<'_>,
    out: &mut String,
) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode material plan")?;
    for name in [
        "WindowAlpha",
        "ParticleLamp",
        "BubblePoint",
        "BubblePixel",
        "SiltPoint",
        "SiltPixel",
    ] {
        let class = format!("Rumoca.Rendering.SubseaParticles.{name}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        let code = materials::emit(&plan, &format!("ev{name}"), &inputs, &fields, false)?;
        stages.add_global(name, code);
    }
    let adapter = rumoca_adapter_threejs::SUBSEA;
    for stage in [
        "SubseaWindow",
        "SubseaWindowOutput",
        "BubbleVertexStage",
        "BubbleFragmentStage",
        "SiltVertexStage",
        "SiltFragmentStage",
    ] {
        let shader = stages.render_str(adapter, minijinja::context!(stage))?;
        writeln!(
            out,
            "export const {stage} = {};",
            serde_json::to_string(&shader)?
        )?;
    }
    out.push_str(&stages.render_str(adapter, minijinja::context!(stage => "bind"))?);
    Ok(())
}

fn survey_instruments(
    session: &mut Session,
    outputs: &Outputs,
    stages: &mut minijinja::Environment<'_>,
    out: &mut String,
) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode material plan")?;
    for name in [
        "MastCalibration",
        "MastLens",
        "PanoramaRay",
        "MastLookup",
        "MastSample",
        "PanoramaColor",
        "EchoPose",
        "EchoVertex",
        "EchoPixel",
    ] {
        let class = format!("Rumoca.Rendering.SurveyInstrument.{name}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        if name == "MastCalibration" {
            let steps = plan["steps"].as_array().context("mast projection")?;
            let inputs = materials::slots(&plan, &inputs)?;
            let mut result = materials::slots(&plan, &fields)?;
            writeln!(
                out,
                "export function mastCalibration({}) {{",
                inputs.join(",")
            )?;
            materials::program(
                out,
                steps,
                inputs,
                name,
                materials::Language::Javascript,
                &mut result,
            )?;
            writeln!(
                out,
                "  return {{azimuthRad:{},fovDegrees:{}}};\n}}",
                result[0], result[1]
            )?;
        } else {
            let code = materials::emit(&plan, &format!("ev{name}"), &inputs, &fields, false)?;
            stages.add_global(name, code);
        }
    }
    let adapter = rumoca_adapter_threejs::SURVEY_INSTRUMENT;
    for stage in ["Mast", "Sonar", "TrainingLine"] {
        for (suffix, vertex) in [("Vertex", true), ("Fragment", false)] {
            let shader = stages.render_str(adapter, minijinja::context!(stage, vertex))?;
            writeln!(
                out,
                "export const {stage}{suffix}Stage = {};",
                serde_json::to_string(&shader)?
            )?;
        }
    }
    out.push_str(&stages.render_str(adapter, minijinja::context!(stage => "Lamp"))?);
    Ok(())
}

/// Emit a browser sampling method from the same solve plan as the shader.
/// A scalar result never needs an object in the inner sampling loop.
fn probe_method(
    out: &mut String,
    class: &str,
    name: &str,
    plan: &serde_json::Value,
    inputs: &str,
    fields: &str,
) -> Result<()> {
    use materials::{Language, program, slots};
    let steps = plan["steps"]
        .as_array()
        .context("expected surface probe equations")?;
    let parameters = slots(plan, inputs)?;
    let mut results = slots(plan, fields)?;

    writeln!(out, "  {name}({}) {{", parameters.join(","))?;
    program(
        out,
        steps,
        parameters,
        class,
        Language::Javascript,
        &mut results,
    )?;
    if let [scalar] = results.as_slice() {
        writeln!(out, "    return {scalar};")?;
    } else {
        let properties = fields
            .split_whitespace()
            .zip(results)
            .map(|(field, value)| format!("{field}:{value}"))
            .collect::<Vec<_>>();
        writeln!(out, "    return {{{}}};", properties.join(","))?;
    }
    writeln!(out, "  }},")?;
    Ok(())
}
