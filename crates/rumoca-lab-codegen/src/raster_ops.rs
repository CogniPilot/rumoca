// SPDX-License-Identifier: Apache-2.0
//! Scalar channels supplied by the texture, vertex and survey bindings.
use crate::materials::{Language, program, slots};
use crate::models::compile;
use anyhow::{Context, Result};
use rumoca_compile::Session;
use rumoca_core::{Expression, Literal, VarName};
use rumoca_ir_flat::Model;
use std::fmt::Write;

pub(crate) const ABI: &[&str] = &[
    "Rumoca.Rendering.SurfaceDetail.TreeDither",
    "Rumoca.Rendering.RayMaterial.RayTint",
    "Rumoca.Rendering.RayMaterial.RayExposure",
    "Rumoca.Rendering.RayMaterial.RayIrradiance",
    "Rumoca.Rendering.RayMaterial.RaySubmerged",
    "Rumoca.Rendering.RayMaterial.RayWaterBody",
    "Rumoca.Rendering.RayMaterial.RayWaterLight",
    "Rumoca.Rendering.RayMaterial.RayDepth",
    "Rumoca.Rendering.RayMaterial.RayNormal",
    "Rumoca.Rendering.FlightMaterial.FlightCorner",
    "Rumoca.Rendering.FlightMaterial.FlightInk",
    "Rumoca.Rendering.FlightMaterial.HeatLookup",
    "Rumoca.Rendering.SurveyProjection.SurveyPoint",
    "Rumoca.Rendering.SurveyProjection.SurveyLight",
    "Rumoca.Rendering.SurveyProjection.SurveyFootprint",
    "Rumoca.Rendering.ReflectedSurface",
    "Rumoca.Rendering.RasterMaterial.RasterPosition",
    "Rumoca.Rendering.RasterMaterial.FaceOrientation",
    "Rumoca.Rendering.RasterMaterial.RasterColor",
    "Rumoca.Rendering.RasterMaterial.TerrainCoordinates",
    "Rumoca.Rendering.RasterMaterial.TerrainSample",
    "Rumoca.Rendering.RasterMaterial.ReliefNormal",
    "Rumoca.Rendering.RasterMaterial.ShadowFootprint",
    "Rumoca.Rendering.RasterMaterial.SunExposure",
    "Rumoca.Rendering.RasterMaterial.ViewSegment",
    "Rumoca.Rendering.RasterMaterial.LampEnabled",
    "Rumoca.Rendering.RasterMaterial.RasterIrradiance",
    "Rumoca.Rendering.RasterMaterial.RasterIllumination",
    "Rumoca.Rendering.RasterMaterial.RasterExposure",
    "Rumoca.Rendering.RasterMaterial.RasterLinear",
    "Rumoca.Rendering.RasterMaterial.RasterRadiance",
    "Rumoca.Rendering.RasterMaterial.BeaconPoint",
    "Rumoca.Rendering.RasterMaterial.BeaconHaze",
    "Rumoca.Rendering.RasterMaterial.PrecipitationPoint",
    "Rumoca.Rendering.RasterMaterial.PrecipitationColor",
];

fn literal<'a>(model: &'a Model, key: &str) -> Result<&'a str> {
    let binding = model
        .variables
        .get(&VarName::new(key))
        .and_then(|v| v.binding.as_ref());
    match binding {
        Some(Expression::Literal {
            value: Literal::String(text),
            ..
        }) => Ok(text),
        _ => anyhow::bail!("Expected a string at SurfaceRules.Names.{key}"),
    }
}

/// Bind both players to the same Modelica clock, route sampling and actor rules.
pub(crate) fn street_rules(outputs: &crate::Outputs, out: &mut String) -> Result<()> {
    use sha2::{Digest, Sha256};
    let mut hash = Sha256::new();
    for name in ["StreetView.mo", "VehicleFleet.mo"] {
        let path = outputs.root.join("modelica/Rumoca/Rendering").join(name);
        let text = std::fs::read_to_string(path)?.replace("\r\n", "\n");
        hash.update((text.len() as u64).to_le_bytes());
        hash.update(text);
    }
    let id = format!("{:x}", hash.finalize());
    if outputs.includes(crate::Host::Bevy) {
        outputs.write("crates/rumoca-lab-bevy/src/street-rules.txt", &id)?;
    }
    if outputs.includes(crate::Host::Web) {
        writeln!(out, "export const streetRules = '{id}';")?;
    }
    Ok(())
}

pub(crate) fn turf_names(session: &mut Session, outputs: &crate::Outputs) -> Result<()> {
    let names = session
        .compile_model_flat_strict_reachable_uncached_with_recovery(
            "Rumoca.Rendering.SurfaceRules.Names",
        )
        .map_err(anyhow::Error::msg)?;
    let lawn = literal(&names, "turf")?;
    let mask = literal(&names, "turfMask")?;
    outputs.write(
        "crates/rumoca-lab/src/scene/generated/turf_names.rs",
        format!("const LAWN: &str = {lawn:?};\nconst MASK: &str = {mask:?};\n"),
    )?;
    Ok(())
}

pub(crate) fn exposure_names(
    session: &mut Session,
    outputs: &crate::Outputs,
    out: &mut String,
) -> Result<()> {
    let names = session
        .compile_model_flat_strict_reachable_uncached_with_recovery(
            "Rumoca.Rendering.SurfaceRules.Names",
        )
        .map_err(anyhow::Error::msg)?;
    let groups = ["sheltered", "hardscape", "soil", "rooftop", "canopy"]
        .map(|key| literal(&names, key))
        .into_iter()
        .collect::<Result<Vec<_>>>()?;
    let room = literal(&names, "room")?;
    if outputs.includes(crate::Host::Bevy) {
        let asphalt = literal(&names, "pavement.pattern")?;
        outputs.write(
            "crates/rumoca-lab-bevy/src/renderer/exposure.rs",
            format!(
                "const SURFACES: [&str; {}] = {groups:?};\nconst ASPHALT: &str = {asphalt:?};\nconst ROOM: &str = {room:?};\n",
                groups.len()
            ),
        )?;
    }
    if outputs.includes(crate::Host::Web) {
        let room = serde_json::to_string(room)?;
        writeln!(
            out,
            "const room={room}.split('|');\nexport const roomReceiver=material=>room.some(key=>(material.name??'').toLowerCase().startsWith(key));"
        )?;
        writeln!(
            out,
            "const surfaces={}.map(list=>list.split('|'));",
            serde_json::to_string(&groups)?
        )?;
        writeln!(
            out,
            "export function surfaceExposure(material) {{\n  const name=(material.name??'').toLowerCase();\n  return Math.max(0,surfaces.findIndex(keys=>keys.some(key=>name.includes(key))));\n}}"
        )?;
    }
    Ok(())
}

// Mesh and material names are supplied by the glTF host. Compile their
// selectors once, then project the material's numeric priority equations.
pub(crate) fn surface_rules(session: &mut Session, path: &str, out: &mut String) -> Result<()> {
    let names = session
        .compile_model_flat_strict_reachable_uncached_with_recovery(
            "Rumoca.Rendering.SurfaceRules.Names",
        )
        .map_err(anyhow::Error::msg)?;
    let class = "Rumoca.Rendering.SurfaceRules.Selection";
    let plan = serde_json::from_str(&compile(session, class, path)?)?;
    let fields = "pavement terrain foliage markings shelter river scenery bark leaves";
    let inputs = slots(&plan, fields)?;
    let mut results = slots(
        &plan,
        "detail ground visible water distant coated treeMotion",
    )?;
    let mut args = String::new();
    for (field, slot) in fields.split_whitespace().zip(&inputs) {
        let text = |key| literal(&names, &format!("{field}.{key}"));
        let source = match text("source")? {
            "mesh" => "mesh.name",
            "material" => "material.name",
            "both" => "mesh.name+' '+material.name",
            other => anyhow::bail!("Unknown surface name source {other}"),
        };
        let pattern = serde_json::to_string(text("pattern")?)?;
        let flags = serde_json::to_string(text("flags")?)?;
        writeln!(out, "const match_{field}=new RegExp({pattern},{flags});")?;
        writeln!(args, "  const {slot}=Number(match_{field}.test({source}));")?;
    }
    writeln!(out, "export function surfaceRoles(mesh,material) {{")?;
    out.push_str(&args);
    let steps = plan["steps"].as_array().context("Missing surface roles")?;
    program(
        out,
        steps,
        inputs,
        class,
        Language::Javascript,
        &mut results,
    )?;
    write!(
        out,
        "  return {{detail:[undefined,'pavement','grass','crown'][{}]",
        results[0]
    )?;
    for (key, value) in ["ground", "visible", "water", "distant", "coated"]
        .iter()
        .zip(&results[1..])
    {
        write!(out, ",{key}:{value}>0")?;
    }
    writeln!(out, ",treeMotion:{}}};\n}}", results[6])?;
    let class = "Rumoca.Rendering.SurfaceDetail.TreeRange";
    let plan = serde_json::from_str(&compile(session, class, path)?)?;
    let inputs = slots(&plan, "eyeX eyeY eyeZ originX originY originZ")?;
    let mut result = slots(&plan, "nearTree")?;
    let steps = plan["steps"].as_array().context("Missing tree range")?;
    writeln!(out, "export function nearTree({}) {{", inputs.join(","))?;
    program(out, steps, inputs, class, Language::Javascript, &mut result)?;
    writeln!(out, "  return {};\n}}", result[0])?;
    Ok(())
}
