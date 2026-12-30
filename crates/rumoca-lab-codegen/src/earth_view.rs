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

const PLANET: &[&str] = &["Column", "Band", "Probe", "ColumnStep"];

const VOLUME: &[&str] = &["CloudProfile", "Moisture"];

const CLOUDS: &[&str] = &[
    "NoiseSite",
    "CloudSite",
    "Warp",
    "Curl",
    "CloudCore",
    "CloudFinish",
    "KeyLight",
    "LightProbe",
    "PathSum",
    "Span",
    "CloudRay",
    "CloudStep",
    "CloudLighting",
    "CloudPoint",
    "CloudScatter",
    "DeckSpan",
    "DeckTap",
    "ShadowProbe",
    "Shaft",
    "RayTap",
    "ShaftLight",
];

const ATLAS: &[&str] = &["ShadowCapture", "ShadowLookup", "ShadowBlend", "RayPoint"];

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

const REFLECTION: &[&str] = &["ReflectionRay", "ReflectionColor"];

const PRECIPITATION: &[&str] = &[
    "FallPlan",
    "FallTap",
    "Shelter",
    "SnowCrystal",
    "FallLight",
    "Over",
];

const LAYER: &[&str] = &["LayerSample", "DisplayLayer"];

const OPTICS: &[&str] = &[
    "GlareGate",
    "LampColor",
    "LightFootprint",
    "LampRadiance",
    "LensPoint",
    "SightLine",
    "Glow",
];

const AERIAL: &[&str] = &["AerialColor"];
const FLOW: &[&str] = &["RayPlan", "BillowTap", "EddyTap", "Transfer"];

pub(crate) fn kernels(session: &mut Session, outputs: &Outputs, file: &str) -> Result<String> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode shader target")?;
    let groups: &[(&str, &[&str])] = match file {
        "EarthView.wgsl" => &[
            ("EarthAtmosphere", CLOUDS),
            ("EarthAtmosphere", PRECIPITATION),
            ("EarthOptics", STARS),
            ("EarthOptics", SKY),
            ("EarthOptics", REFLECTION),
            ("OceanDome", &["DomeStars"]),
            ("EarthOptics", OPTICS),
            ("Volume", FLOW),
            ("EarthOptics", AERIAL),
        ],
        "Flow.glsl" => &[("Volume", FLOW), ("Volume", &["StraightInk"])],
        "Astronomy.glsl" => &[("EarthOptics", STARS)],
        "Dome.glsl" => &[
            ("EarthOptics", SKY),
            ("EarthOptics", REFLECTION),
            ("EarthOptics", &["DomeRay", "DomePixel"]),
        ],
        "VolumeDepth.glsl" => &[("ViewSample", &["SurfaceDistance", "VolumeDepth"])],
        "CloudLayer.glsl" => &[
            ("EarthAtmosphere", LAYER),
            ("EarthAtmosphere", PRECIPITATION),
        ],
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
            let wgsl = !file.ends_with(".glsl");
            let symbol = format!("ev{name}");
            let code = if (package, name) == ("Volume", "Transfer") {
                let [count] = dimensions(session, "Rumoca.Rendering.Volume.Materials", ["count"])?;
                materials::specialize(&plan, &symbol, &inputs, &fields, wgsl, "kind", 0..count)
            } else {
                materials::emit(&plan, &symbol, &inputs, &fields, wgsl)
            }
            .with_context(|| class)?;
            writeln!(kernels, "{code}")?;
        }
    }
    if file.starts_with("PlanetView.") || file == "planet.wesl" {
        let (plan, inputs, fields) = material(session, "Rumoca.Rendering.PlanetPixel", path)?;
        kernels.push_str(&materials::emit(
            &plan,
            "evPlanetPixel",
            &inputs,
            &fields,
            !file.ends_with(".glsl"),
        )?);
    }
    Ok(kernels)
}

pub(crate) fn planet(
    session: &mut Session,
    outputs: &Outputs,
    stages: &minijinja::Environment<'_>,
) -> Result<()> {
    let kernels = kernels(session, outputs, "PlanetView.wgsl")?;
    let shader = stages.render_str(
        include_str!("../targets/material/planet.wesl.jinja"),
        minijinja::context!(kernels, orbital_volume => true),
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

fn dimensions<const N: usize>(
    session: &mut Session,
    model: &str,
    keys: [&str; N],
) -> Result<[i64; N]> {
    use rumoca_core::{Expression, Literal, VarName};
    let layout = session
        .compile_model_flat_strict_reachable_uncached_with_recovery(model)
        .map_err(anyhow::Error::msg)?;
    let mut result = [0; N];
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
    let depth = rumoca_adapter_threejs::depth_image(
        stages,
        &sensor.remove("DepthPixel").context("depth sensor kernel")?,
    )?;
    let flow = rumoca_adapter_threejs::optical_flow(stages, &sensor, patch, search)?;
    for (name, source) in [("CameraDepthStage", depth), ("OpticalFlowStage", flow)] {
        writeln!(
            out,
            "export const {name} = {};",
            serde_json::to_string(&source)?
        )?;
    }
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
    crate::water_ops::control(
        session,
        path,
        out,
        "Rumoca.Rendering.SurveyInstrument.MastCalibration",
        "mastCalibration",
        false,
    )?;
    for name in [
        "MastRay",
        "MastLookup",
        "MastSample",
        "PanoramaColor",
        "EchoSplat",
        "EchoPixel",
    ] {
        let class = format!("Rumoca.Rendering.SurveyInstrument.{name}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        let symbol = format!("ev{name}");
        let code = materials::emit(&plan, &symbol, &inputs, &fields, false)?;
        rumoca_adapter_threejs::bind_preview(stages, &symbol, &inputs, &fields, code)?;
    }
    rumoca_adapter_threejs::survey_preview(stages, out)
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
