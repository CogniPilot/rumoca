//! Emit both shader ABIs from the same checked scalar assignment plan.
use crate::{
    Host, Outputs,
    models::{MATERIAL_PLAN, SHADERS_DIR, compile},
};
use anyhow::{Context, Result, ensure};
use rumoca_compile::Session;
use serde_json::Value;
use std::{collections::BTreeMap, fmt::Write, fs};

const SEA_ABI: &[&str] = &[
    "Rumoca.Rendering.OceanMesh.WakeWindow",
    "Rumoca.Rendering.SeaSample.Tile",
    "Rumoca.Rendering.SeaSample.Spectrum",
    "Rumoca.Rendering.SeaSample.VesselPatch",
    "Rumoca.Rendering.SeaSample.GridElevations",
    "Rumoca.Rendering.SeaSample.HarborWave",
    "Rumoca.Rendering.SeaSample.Bed",
    "Rumoca.Rendering.SeaSample.ShortWeight",
    "Rumoca.Rendering.SeaSample.ShortMode",
    "Rumoca.Rendering.SeaSample.WaveGradient",
    "Rumoca.Rendering.SeaSample.SeaIntersection",
    "Rumoca.Rendering.SeaLight.FacetFootprint",
    "Rumoca.Rendering.SeaLight.FacetBand",
    "Rumoca.Rendering.SeaLight.FacetSlope",
    "Rumoca.Rendering.SeaLight.ShoalSamples",
    "Rumoca.Rendering.SeaLight.Shallows",
    "Rumoca.Rendering.SeaLight.SternCoordinates",
    "Rumoca.Rendering.SeaLight.CrestSample",
    "Rumoca.Rendering.SeaLight.CrestCoverage",
    "Rumoca.Rendering.SeaLight.SeaNormal",
    "Rumoca.Rendering.SeaLight.SeaReflection",
    "Rumoca.Rendering.SeaLight.MirrorProbe",
    "Rumoca.Rendering.SeaLight.MirrorPixel",
    "Rumoca.Rendering.SeaLight.BentRay",
    "Rumoca.Rendering.SeaLight.TransmissionHit",
    "Rumoca.Rendering.SeaLight.TransmissionProbe",
    "Rumoca.Rendering.SeaLight.TransmissionFootprint",
    "Rumoca.Rendering.SeaLight.Refraction",
    "Rumoca.Rendering.SeaLight.Radiance",
    "Rumoca.Rendering.SeaLight.VisibleWater",
];

const VIEW_ABI: &[&str] = &[
    "Rumoca.Rendering.CityFinish.PaneFinish",
    "Rumoca.Rendering.ViewSample.PrimaryRay",
    "Rumoca.Rendering.ViewSample.ViewportPixel",
    "Rumoca.Rendering.ViewSample.ProjectedDepth",
    "Rumoca.Rendering.ViewSample.ScreenPoint",
    "Rumoca.Rendering.ViewSample.DepthRange",
    "Rumoca.Rendering.ViewSample.LayerColor",
    "Rumoca.Rendering.ViewSample.LinearColor",
    "Rumoca.Rendering.ViewSample.RayCamera",
    "Rumoca.Rendering.ViewSample.RayContact",
    "Rumoca.Rendering.ViewSample.RayAdvance",
    "Rumoca.Rendering.ViewSample.RayLight",
    "Rumoca.Rendering.ViewSample.RayLayer",
    "Rumoca.Rendering.ViewSample.RayScene",
];

const ABI: &[&str] = &[
    "Rumoca.Rendering.WorldTiles.TileCoverage",
    "Rumoca.Rendering.RasterMaterial.LocalSurface",
    "Rumoca.Rendering.SurfaceDetail.ReflectionRay",
    "Rumoca.Rendering.SurfaceDetail.AirframeFootprint",
    "Rumoca.Rendering.SurfaceDetail.SurfaceEmission",
    "Rumoca.Rendering.SurfaceDetail.RoomLight",
    "Rumoca.Rendering.SurfaceDetail.RoomGlow",
    "Rumoca.Rendering.SurfaceDetail.TextureNoise",
    "Rumoca.Rendering.SurfaceDetail.TextureCloud",
    "Rumoca.Rendering.SurfaceDetail.PavementGrain",
    "Rumoca.Rendering.SurfaceDetail.PavementFissures",
    "Rumoca.Rendering.SurfaceDetail.PavementTint",
    "Rumoca.Rendering.SurfaceDetail.GrassTint",
    "Rumoca.Rendering.SurfaceDetail.SeasonCover",
    "Rumoca.Rendering.SurfaceDetail.Deposit",
    "Rumoca.Rendering.SurfaceDetail.FilmBlend",
    "Rumoca.Rendering.SurfaceDetail.TreeRange",
    "Rumoca.Rendering.SurfaceDetail.TreeMask",
    "Rumoca.Rendering.SurfaceDetail.BladeMotion",
    "Rumoca.Rendering.SurfaceDetail.TreeMotion",
    "Rumoca.Rendering.CityFinish.CityPane",
    "Rumoca.Rendering.CityFinish.WindowLight",
    "Rumoca.Rendering.CityFinish.FacadeFinish",
    "Rumoca.Rendering.SurfaceDetail.CrownTint",
    "Rumoca.Rendering.SurfaceDetail.AirframeTint",
    "Rumoca.Rendering.SurfaceDetail.LampProjection",
    "Rumoca.Rendering.SurfaceDetail.RiverView",
    "Rumoca.Rendering.SurfaceDetail.SurveyWaterView",
    "Rumoca.Rendering.SurfaceDetail.RiverTint",
    "Rumoca.Rendering.DisplayTransfer",
    "Rumoca.Rendering.SurfaceFinish",
    "Rumoca.Rendering.ScenePixel",
    "Rumoca.Rendering.AerialPerspective",
    "Rumoca.Rendering.WaterPath",
    "Rumoca.Rendering.Surface",
    "Rumoca.Rendering.WaterGrid",
    "Rumoca.Rendering.WaterPatch",
    "Rumoca.Rendering.WaterBow",
    "Rumoca.Rendering.WaterTrail",
    "Rumoca.Rendering.WaterFoam",
    "Rumoca.Rendering.WaterDroplet",
    "Rumoca.Rendering.WaterSprayPixel",
    "Rumoca.Rendering.WaterGrain",
    "Rumoca.Rendering.WaterBubbles",
    "Rumoca.Rendering.WaterFacets",
    "Rumoca.Rendering.WaterRay",
    "Rumoca.Rendering.WaterPixel",
    "Rumoca.Rendering.RasterMaterial.RasterBeam",
    "Rumoca.Rendering.RasterMaterial.PrintRegion",
    "Rumoca.Rendering.EarthSky",
    "Rumoca.Rendering.CloudTransmission",
    "Rumoca.Rendering.CloudErosion",
    "Rumoca.Rendering.FlightMaterial.HeatRegion",
    "Rumoca.Rendering.SolarLens.Flare",
    "Rumoca.Rendering.ParticleVertex",
    "Rumoca.Rendering.ParticleCoverage",
    "Rumoca.Rendering.CloudInterval",
    "Rumoca.Rendering.AirfieldLamp.AirfieldVertex",
    "Rumoca.Rendering.AirfieldLamp.AirfieldFragment",
    "Rumoca.Rendering.WaterView.WaterHorizon",
    "Rumoca.Rendering.LampProfile",
    "Rumoca.Rendering.LampGlare",
    "Rumoca.Rendering.LampGlare.GlarePixel",
    "Rumoca.Rendering.LampPixel",
    "Rumoca.Rendering.SolarOptics",
];

pub(crate) fn slots(plan: &Value, fields: &str) -> Result<Vec<String>> {
    fields
        .split_whitespace()
        .map(|field| {
            plan["bindings"][field]
                .as_str()
                .map(str::to_owned)
                .with_context(|| format!("missing material binding {field}"))
        })
        .collect()
}

fn signature(
    out: &mut String,
    name: &str,
    fields: &[&str],
    parameters: &[String],
    wgsl: bool,
) -> Result<()> {
    let result = if fields.len() > 4 {
        let ty = format!("{name}Result");
        write!(out, "struct {ty} {{ ")?;
        for field in fields {
            if wgsl {
                write!(out, "{field}: f32, ")?;
            } else {
                write!(out, "float {field}; ")?;
            }
        }
        writeln!(out, "}}{}", if wgsl { "" } else { ";" })?;
        ty
    } else if wgsl {
        "vec4f".into()
    } else {
        "vec4".into()
    };
    let args = parameters
        .iter()
        .map(|s| {
            if wgsl {
                format!("{s}: f32")
            } else {
                format!("float {s}")
            }
        })
        .collect::<Vec<_>>()
        .join(", ");
    if wgsl {
        writeln!(out, "fn {name}({args}) -> {result} {{")?;
    } else {
        writeln!(out, "{result} {name}({args}) {{")?;
    }
    Ok(())
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Language {
    Wgsl,
    Glsl,
    Javascript,
}

// The scalar program validator and browser module scope must agree on every
// intrinsic, including those used only by a nested Modelica component.
const MATH: &[&str] = &[
    "abs", "acos", "asin", "atan2", "cos", "exp", "floor", "log", "max", "min", "pow", "sin",
    "sqrt",
];

pub(crate) fn browser_intrinsics(out: &mut String) {
    out.push_str("\nconst { ");
    out.push_str(&MATH.join(", "));
    out.push_str(" } = Math;\nconst select = (a,b,useB) => useB ? b : a;\n");
}

// Nested Modelica components copy inputs and outputs between many scalar
// slots. Resolve each identifier against the previous steps before emitting
// a local. Keep the exact order and spelling of arithmetic operations.
fn resolve_term(term: &str, defined: &BTreeMap<String, String>, name: &str) -> Result<String> {
    let boundary = |c: char| !c.is_ascii_alphanumeric() && c != '_';
    let mut resolved = String::with_capacity(term.len());
    for chunk in term.split_inclusive(boundary) {
        let word = chunk.trim_end_matches(boundary);
        if word.is_empty()
            || word.starts_with(|ch: char| ch.is_ascii_digit())
            || word == "select"
            || MATH.contains(&word)
        {
            resolved.push_str(chunk);
        } else {
            let slot = defined
                .get(word)
                .with_context(|| format!("{name} uses an unsupported material operation {word}"))?;
            resolved.push_str(slot);
            resolved.push_str(&chunk[word.len()..]);
        }
    }
    Ok(resolved)
}

pub(crate) fn program(
    out: &mut String,
    steps: &[Value],
    inputs: Vec<String>,
    name: &str,
    language: Language,
    outputs: &mut [String],
) -> Result<()> {
    let mut defined: BTreeMap<_, _> = inputs.into_iter().map(|s| (s.clone(), s)).collect();
    let mut expressions = BTreeMap::<String, String>::new();
    let ty = match language {
        Language::Wgsl => "let",
        Language::Glsl => "float",
        Language::Javascript => "const",
    };
    for step in steps {
        let step = step.as_object().context("material assignment expected")?;
        let mut assigned = Vec::with_capacity(step.len());
        for (slot, value) in step {
            ensure!(
                !defined.contains_key(slot),
                "{name} requires mutable local storage"
            );
            let mut term = value
                .as_str()
                .context("material expression expected")?
                .replace("rumoca_real_min(", "min(")
                .replace("rumoca_real_max(", "max(")
                .replace("rumoca_real_pow(", "pow(")
                .replace("rumoca_real_atan2(", "atan2(");
            term = resolve_term(&term, &defined, name)?;
            if let Some(prior) = defined.get(&term).or_else(|| expressions.get(&term)) {
                assigned.push((slot.clone(), prior.clone()));
                continue;
            }
            expressions.insert(term.clone(), slot.clone());
            assigned.push((slot.clone(), slot.clone()));
            if language == Language::Glsl {
                term = term
                    .replace("select(", &format!("{name}Select("))
                    .replace("atan2(", "atan(");
            }
            writeln!(out, "  {ty} {slot} = {term};")?;
        }
        defined.extend(assigned);
    }
    for output in outputs {
        *output = defined
            .get(output)
            .with_context(|| format!("{name} has no assignment for {output}"))?
            .clone();
    }
    Ok(())
}

/// Call the same checked program with a constant selector for each common
/// case. Inlining can then discard unused material laws before the GPU
/// evaluates both arms of a select. Other values keep their original semantics.
pub(crate) fn specialize(
    plan: &Value,
    name: &str,
    inputs: &str,
    outputs: &str,
    wgsl: bool,
    selector: &str,
    cases: std::ops::Range<i64>,
) -> Result<String> {
    let fields: Vec<_> = outputs.split_whitespace().collect();
    ensure!(fields.len() <= 4, "{name} must return a color vector");
    let branch = format!("{name}Kernel");
    let mut source = emit(plan, &branch, inputs, outputs, wgsl)?;
    let index = inputs
        .split_whitespace()
        .position(|input| input == selector)
        .with_context(|| format!("{name} has no input {selector}"))?;
    let mut args = slots(plan, inputs)?;
    source.push('\n');
    signature(&mut source, name, &fields, &args, wgsl)?;
    let original = args[index].clone();
    for key in cases {
        args[index] = format!("{key}.0");
        let call = args.join(", ");
        writeln!(
            source,
            "  if ({original} == {key}.0) {{ return {branch}({call}); }}"
        )?;
    }
    args[index] = original;
    write!(source, "  return {branch}({});\n}}", args.join(", "))?;
    Ok(source)
}

pub(crate) fn emit(
    plan: &Value,
    name: &str,
    inputs: &str,
    outputs: &str,
    wgsl: bool,
) -> Result<String> {
    let mut out = format!("// {inputs} -> {outputs}\n");
    let steps = plan["steps"]
        .as_array()
        .context("expected material steps")?;
    let fields: Vec<_> = outputs.split_whitespace().collect();
    if !wgsl
        && steps
            .iter()
            .any(|step| step.to_string().contains("select("))
    {
        writeln!(
            out,
            "float {name}Select(float a, float b, bool useB) {{ return useB ? b : a; }}"
        )?;
    }
    let parameters = slots(plan, inputs)?;
    signature(&mut out, name, &fields, &parameters, wgsl)?;
    let mut channels = slots(plan, outputs)?;
    program(
        &mut out,
        steps,
        parameters,
        name,
        if wgsl { Language::Wgsl } else { Language::Glsl },
        &mut channels,
    )?;
    while channels.len() < 4 {
        channels.push("0.0".into());
    }
    let result = if fields.len() > 4 {
        format!("{name}Result")
    } else if wgsl {
        "vec4f".into()
    } else {
        "vec4".into()
    };
    write!(out, "  return {result}({});\n}}", channels.join(", "))?;
    Ok(out)
}

fn solar_binding(session: &mut Session, path: &str, out: &mut String) -> Result<()> {
    let class = "Rumoca.Rendering.SolarLens.Projection";
    let plan: Value = serde_json::from_str(&compile(session, class, path)?)?;
    let steps = plan["steps"]
        .as_array()
        .context("expected solar projection equations")?;
    let inputs = slots(&plan, "x y z sunUp height scaleX scaleY shiftX shiftY")?;
    let mut result = slots(&plan, "sourceX sourceY pixelPitch principalX principalY")?;
    writeln!(
        out,
        "export function projectSun(out, principal, {}) {{",
        inputs.join(",")
    )?;
    program(out, steps, inputs, class, Language::Javascript, &mut result)?;
    writeln!(out, "  principal?.set({},{});", result[3], result[4])?;
    writeln!(
        out,
        "  return out.set({},{},{});\n}}",
        result[0], result[1], result[2]
    )?;
    Ok(())
}

// Decide whether to bind a reflection pass before submitting a draw. Both
// browser APIs use this projection of the Modelica material.
fn reflection_binding(session: &mut Session, path: &str, out: &mut String) -> Result<()> {
    let class = "Rumoca.Rendering.SurfaceDetail.Reflection";
    let plan: Value = serde_json::from_str(&compile(session, class, path)?)?;
    let steps = plan["steps"]
        .as_array()
        .context("Expected reflection equations")?;
    let inputs = slots(&plan, "metalness roughness transparent")?;
    let mut result = slots(&plan, "reflective")?;
    let fields = format!(
        "metalness: {} = 0, roughness: {} = 1, transparent: {} = false",
        inputs[0], inputs[1], inputs[2]
    );
    writeln!(out, "export function reflective({{ {fields} }}) {{")?;
    program(out, steps, inputs, class, Language::Javascript, &mut result)?;
    writeln!(out, "  return {} > 0;\n}}", result[0])?;
    Ok(())
}

fn binding(stages: &minijinja::Environment<'_>, outputs: &Outputs, file: &str) -> Result<String> {
    let path = outputs
        .root
        .join("crates/rumoca-lab-codegen/targets/material")
        .join(format!("{file}.jinja"));
    let template =
        fs::read_to_string(&path).with_context(|| format!("reading {}", path.display()))?;
    stages
        .render_str(&template, minijinja::context!())
        .with_context(|| format!("binding {file}"))
}

fn earth_stages(
    stages: &mut minijinja::Environment<'_>,
    session: &mut Session,
    outputs: &Outputs,
    materials: String,
) -> Result<()> {
    stages.add_global(
        "kernels",
        crate::earth_view::kernels(session, outputs, "EarthView.wgsl")?,
    );
    if outputs.includes(Host::WebGpu) {
        stages.add_global("group", 2);
        stages.add_global("first", 0);
        let view = binding(stages, outputs, "EarthView.wgsl")?;
        outputs.write(&format!("{SHADERS_DIR}/EarthView.wgsl"), view)?;
        stages.add_global("group", 0);
        let depth_view = binding(stages, outputs, "EarthView.wgsl")?;
        stages.add_global("view", depth_view);
        for (file, msaa) in [("EarthDepth.wgsl", false), ("EarthDepthMsaa.wgsl", true)] {
            stages.add_global("msaa", msaa);
            let source = binding(stages, outputs, "EarthDepth.wgsl")?;
            outputs.write(&format!("{SHADERS_DIR}/{file}"), source)?;
        }
        stages.add_global("rayCaustics", binding(stages, outputs, "RayCaustics.wgsl")?);
        let ray = binding(stages, outputs, "EarthRay.wgsl")?;
        outputs.write(&format!("{SHADERS_DIR}/EarthRay.wgsl"), ray)?;
    }
    if outputs.includes(Host::Bevy) {
        stages.add_global("group", "constants::MATERIAL_BIND_GROUP");
        for (file, first) in [("earth.wesl", 0), ("viewport.wesl", 8)] {
            stages.add_global("first", first);
            let view = binding(stages, outputs, "EarthView.wgsl")?;
            stages.add_global("earth", format!("{materials}\n{view}"));
            let source = binding(stages, outputs, file)?;
            outputs.write(&format!("{SHADERS_DIR}/{file}"), source)?;
        }
        stages.add_global(
            "kernels",
            crate::earth_view::kernels(session, outputs, "planet.wesl")?,
        );
        stages.add_global("materials", materials);
        for file in [
            "raster.wesl",
            "tree.wesl",
            "ocean_water.wesl",
            "planet.wesl",
        ] {
            let source = binding(stages, outputs, file)?;
            outputs.write(&format!("{SHADERS_DIR}/{file}"), source)?;
        }
    }
    Ok(())
}

fn ocean_stages(
    stages: &mut minijinja::Environment<'_>,
    outputs: &Outputs,
    glsl: &mut String,
) -> Result<()> {
    stages.add_global("layoutOnly", true);
    stages.add_global("oceanCamera", binding(stages, outputs, "WaveField.wgsl")?);
    stages.add_global("layoutOnly", false);
    for (key, name) in [
        ("waveField", "WaveField"),
        ("skyField", "OceanSky"),
        ("rayWater", "RayWater"),
    ] {
        let program = binding(stages, outputs, &format!("{name}.wgsl"))?;
        stages.add_global(key, program);
    }
    let clouds = binding(stages, outputs, "CloudMap.wgsl")?;
    if outputs.includes(Host::Web) {
        writeln!(
            glsl,
            "export const cloudPass = {};",
            serde_json::to_string(&clouds)?
        )?;
    } else {
        outputs.write(&format!("{SHADERS_DIR}/CloudMap.wgsl"), clouds)?;
    }
    let ocean = binding(stages, outputs, "OceanView.wgsl")?;
    outputs.write(&format!("{SHADERS_DIR}/OceanView.wgsl"), ocean)
}

fn shore_stages(
    session: &mut Session,
    stages: &mut minijinja::Environment<'_>,
    outputs: &Outputs,
    path: &str,
) -> Result<()> {
    let mut source = String::from("// Generated from Rumoca.Rendering.Shore and ShoreSample\n");
    browser_intrinsics(&mut source);
    // The preview is the only client of these draws. Compile each survey
    // kernel once for both its mesh samples and the corresponding vertex stage.
    for class in [
        "Rumoca.Rendering.Shore.ShoreSky",
        "Rumoca.Rendering.Shore.ShorePacket",
        "Rumoca.Rendering.ShoreSample.ShoreIndex",
        "Rumoca.Rendering.ShoreSample.ShoreLine",
        "Rumoca.Rendering.ShoreSample.ShoreCoordinate",
        "Rumoca.Rendering.ShoreSample.ShoreSurface",
        "Rumoca.Rendering.ShoreSample.ShoreWash",
        "Rumoca.Rendering.ShoreSample.ShoreMotion",
        "Rumoca.Rendering.ShoreSample.ShoreCrest",
        "Rumoca.Rendering.ShoreSample.ShoreLaunch",
        "Rumoca.Rendering.ShoreSample.ShoreDiameter",
        "Rumoca.Rendering.ShoreSample.ShoreEye",
        "Rumoca.Rendering.ShoreSample.ShoreSand",
        "Rumoca.Rendering.ShoreSample.ShoreStencil",
        "Rumoca.Rendering.ShoreSample.ShoreSea",
        "Rumoca.Rendering.ShoreSample.ShoreCover",
        "Rumoca.Rendering.ShoreSample.ShoreDisc",
        "Rumoca.Rendering.ShoreSample.Section",
        "Rumoca.Rendering.ShoreSample.Resolution",
        "Rumoca.Rendering.ShoreSample.DropSeed",
    ] {
        let name = rumoca_core::top_level_last_segment(class);
        let (plan, inputs, fields) = crate::models::material(session, class, path)?;
        let cpu_only = matches!(name, "Section" | "Resolution" | "DropSeed");
        if !cpu_only {
            let kernel = emit(&plan, &format!("earth{name}"), &inputs, &fields, false)?;
            stages.add_global(name, kernel);
        }
        if cpu_only || matches!(name, "ShoreIndex" | "ShoreLine") {
            crate::flight::function(&mut source, &plan, name, &inputs, &fields)?;
        }
    }
    let programs = rumoca_adapter_threejs::terrain_programs(stages)?;
    writeln!(source, "export const programs = {programs};")?;
    outputs.write("packages/lab/viewer/generated/coastal-view.mjs", source)
}

// Keep stage-specific equations with their bindings. In particular the survey
// and particle pipelines can compile independently of the atmosphere library.
fn shader_group(class: &str) -> Option<&'static str> {
    let (namespace, model) = rumoca_core::split_last_top_level(class)?;
    match namespace {
        "Rumoca.Rendering.WaterQuery" => Some("WaterQuery"),
        "Rumoca.Rendering.VesselSpray" => Some("VesselSpray"),
        "Rumoca.Rendering.SurveyProjection" => Some("SurveyProjection"),
        "Rumoca.Rendering.FlightMaterial" => Some("FlightMaterial"),
        "Rumoca.Rendering.SurfaceDetail"
            if matches!(
                model,
                "TreeRange" | "TreeMotion" | "TreeDither" | "BladeMotion"
            ) =>
        {
            Some("Trees")
        }
        "Rumoca.Rendering.SeaSample" | "Rumoca.Rendering.OceanMesh" => Some("SeaSample"),
        "Rumoca.Rendering.SeaLight" => Some("SeaLight"),
        "Rumoca.Rendering.OceanCloud" if model == "VaporLookup" => Some("OceanVapor"),
        "Rumoca.Rendering.OceanCloud" if model.starts_with("Sky") => Some("SkyField"),
        "Rumoca.Rendering.OceanCloud" => Some("CloudMap"),
        "Rumoca.Rendering.UnderwaterLight" => Some("UnderwaterLight"),
        "Rumoca.Rendering" if model == "OceanReflection" => Some("UnderwaterLight"),
        "Rumoca.Rendering.RayCaustics" => Some("RayCaustics"),
        "Rumoca.Rendering.RayMaterial" => Some("RayMaterial"),
        "Rumoca.Rendering.RasterMaterial" if model == "RasterBeam" => None,
        "Rumoca.Rendering.WorldTiles" if model == "TileCoverage" => Some("TileCoverage"),
        "Rumoca.Rendering.CityFinish" if model == "FacadeFinish" => Some("FacadeFinish"),
        "Rumoca.Rendering.RasterMaterial" if model == "LocalSurface" => Some("LocalSurface"),
        "Rumoca.Rendering.RasterMaterial" if model == "PrintRegion" => Some("PrintRegion"),
        "Rumoca.Rendering.RasterMaterial" => Some("RasterMaterial"),
        "Rumoca.Rendering.ViewSample" => match model {
            "RayLayer" | "RayScene" => Some("Ray"),
            "RayCamera" | "RayContact" | "RayAdvance" | "RayLight" => Some("LocalRay"),
            _ => None,
        },
        "Rumoca.Rendering" if model == "ReflectedSurface" => Some("ReflectedSurface"),
        _ => None,
    }
}

fn three_view_stages(
    session: &mut Session,
    outputs: &Outputs,
    stages: &mut minijinja::Environment<'_>,
    glsl: &mut String,
) -> Result<()> {
    for name in ["PlanetView", "CloudView"] {
        let file = format!("{name}.glsl");
        stages.add_global(
            "kernels",
            crate::earth_view::kernels(session, outputs, &file)?,
        );
        let view = rumoca_adapter_threejs::render(stages, &file)?;
        if name == "PlanetView" {
            writeln!(
                glsl,
                "export const {name} = {};",
                serde_json::to_string(&view)?
            )?;
        }
        stages.add_global(name, view);
    }
    crate::earth_view::sky(session, outputs, stages, glsl)
}

fn write_bindings(stages: &minijinja::Environment<'_>, outputs: &Outputs) -> Result<()> {
    outputs.write(
        &format!("{SHADERS_DIR}/WaterBindings.wgsl"),
        stages.get_template("water-field")?.render(())?,
    )?;
    for file in [
        "RasterBindings.wgsl",
        "FlightBindings.wgsl",
        "SprayBindings.wgsl",
        "LampBindings.wgsl",
    ] {
        let source = binding(stages, outputs, file)?;
        outputs.write(&format!("{SHADERS_DIR}/{file}"), source)?;
    }
    Ok(())
}

fn material_classes() -> impl Iterator<Item = (&'static str, bool)> {
    let shared = ABI.iter().chain(crate::water_ops::ABI);
    let gpu_only = VIEW_ABI
        .iter()
        .chain(crate::raster_ops::ABI)
        .chain(crate::water_ops::RAY_ABI)
        .chain(crate::sky::ABI)
        .chain(SEA_ABI);
    shared
        .map(|&class| (class, true))
        .chain(gpu_only.map(|&class| (class, false)))
}

pub(crate) fn render(
    session: &mut Session,
    outputs: &Outputs,
    mut stages: minijinja::Environment<'_>,
) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode shader target")?;
    let mut glsl = String::from("// Generated from Modelica by rumoca-lab-codegen\n");
    let mut wgsl = glsl.clone();
    let mut projections = glsl.clone();
    if outputs.includes(Host::Web) {
        browser_intrinsics(&mut projections);
        browser_intrinsics(&mut glsl);
    }
    stages.set_undefined_behavior(minijinja::UndefinedBehavior::Strict);
    stages.add_template(
        "water-field",
        include_str!("../targets/material/WaterBindings.jinja"),
    )?;
    let mut gpu = BTreeMap::<_, String>::new();
    for (class, web) in material_classes() {
        let model = rumoca_core::top_level_last_segment(class);
        let (plan, inputs, outputs_list) = crate::models::material(session, class, path)?;
        // The standalone Surface kernel also applies a display transfer.
        // Compositing needs its linear channels before that last operation.
        let fields = if model == "Surface" {
            "linearRed linearGreen linearBlue"
        } else {
            &outputs_list
        };
        let name = format!("earth{model}");
        let target = match shader_group(class) {
            Some(group) => gpu.entry(group).or_default(),
            None => &mut wgsl,
        };
        writeln!(target, "{}", emit(&plan, &name, &inputs, fields, true)?)?;
        if !web || !outputs.includes(Host::Web) {
            continue;
        }
        let function = emit(&plan, &name, &inputs, fields, false)?;
        rumoca_adapter_threejs::bind_material(
            &mut stages,
            &mut glsl,
            model,
            &inputs,
            fields,
            function,
        )?;
    }
    stages.add_global("gpu", gpu);
    wgsl.push_str(&binding(&stages, outputs, "SurfaceBindings.wgsl")?);
    outputs.write(&format!("{SHADERS_DIR}/earth.wgsl"), &wgsl)?;
    stages.add_global(
        "underwaterLight",
        binding(&stages, outputs, "UnderwaterLight.wgsl")?,
    );
    if outputs.includes(Host::WebGpu) {
        ocean_stages(&mut stages, outputs, &mut projections)?;
    }
    earth_stages(&mut stages, session, outputs, wgsl)?;
    crate::raster_ops::street_rules(outputs, &mut projections)?;
    crate::raster_ops::exposure_names(session, outputs, &mut projections)?;
    write_bindings(&stages, outputs)?;
    if outputs.includes(Host::WebGpu) {
        crate::earth_view::planet(session, outputs, &stages)?;
    }
    if outputs.includes(Host::Web) {
        crate::sky::cloud_motion(session, path, &mut projections)?;
        shore_stages(session, &mut stages, outputs, path)?;
        crate::earth_view::shell_offsets(session, path, &mut projections)?;
        crate::earth_view::exposure(session, outputs, &mut projections)?;
        three_view_stages(session, outputs, &mut stages, &mut glsl)?;
        solar_binding(session, path, &mut projections)?;
        reflection_binding(session, path, &mut projections)?;
        crate::raster_ops::surface_rules(session, path, &mut projections)?;
        rumoca_adapter_threejs::emit_stages(&mut stages, &mut glsl)?;
        crate::island::pier_layout(session, &mut projections)?;
        crate::ocean::race_controls(session, path, &mut projections)?;
        crate::island::render(session, path, &mut stages, &mut glsl)?;
        crate::water_ops::stages(&mut stages, &mut glsl, session, path)?;
        crate::water_ops::material_controls(session, path, &mut projections)?;
        crate::entity_views::render(session, &outputs.root, path, &mut projections)?;
        outputs.write(
            "packages/lab/viewer/generated/scene-projections.mjs",
            projections,
        )?;
        writeln!(glsl, "export * from './scene-projections.mjs';")?;
        outputs.write("packages/lab/viewer/generated/earth-materials.mjs", glsl)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn specializations_preserve_port_order_and_fall_back_for_other_values() -> Result<()> {
        let plan = json!({
            "bindings":{"kind":"p0","strength":"p7","red":"y1"},
            "steps":[{"y1":"p0 * p7"}]
        });
        for wgsl in [false, true] {
            let source = specialize(
                &plan,
                "sampleCell",
                "strength kind",
                "red",
                wgsl,
                "kind",
                0..2,
            )?;
            assert!(source.contains("if (p0 == 1.0) { return sampleCellKernel(p7, 1.0); }"));
            assert!(source.ends_with("return sampleCellKernel(p7, p0);\n}"));
            assert_eq!(source.matches("p0 * p7").count(), 1);
            assert!(
                specialize(&plan, "cell", "strength kind", "red", wgsl, "class", 0..2).is_err()
            );
        }
        Ok(())
    }

    #[test]
    fn nested_ports_reuse_values_without_changing_evaluation_order() -> Result<()> {
        let steps = [
            json!({"y0":"p1","y1":"p10"}),
            json!({"y2":"y0"}),
            json!({"y3":"max(y2,y1)"}),
            json!({"y4":"max(p1,p10)","y5":"max(p10,p1)"}),
        ];
        for target in [Language::Glsl, Language::Wgsl, Language::Javascript] {
            let mut source = String::new();
            let mut outputs = ["y0", "y2", "y3", "y4", "y5"].map(String::from);
            program(
                &mut source,
                &steps,
                vec!["p1".into(), "p10".into()],
                "optics",
                target,
                &mut outputs,
            )?;
            assert_eq!(outputs, ["p1", "p1", "y3", "y3", "y5"]);
            assert_eq!(source.lines().count(), 2);
            assert!(source.contains("y3 = max(p1,p10)"));
            assert!(source.contains("y5 = max(p10,p1)"));
        }
        Ok(())
    }

    #[test]
    fn port_reuse_preserves_checked_step_boundaries() {
        for steps in [
            vec![json!({"y0":"p0","y1":"y0"})],
            vec![json!({"y0":"p0"}), json!({"y0":"p0"})],
            vec![json!({"y1":"p0"})],
        ] {
            let result = program(
                &mut String::new(),
                &steps,
                vec!["p0".into()],
                "optics",
                Language::Glsl,
                &mut ["y0".into()],
            );
            assert!(result.is_err());
        }
    }
}
