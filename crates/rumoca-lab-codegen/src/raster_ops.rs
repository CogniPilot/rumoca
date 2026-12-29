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
    let fields = "pavement terrain foliage markings shelter river scenery";
    let inputs = slots(&plan, fields)?;
    let mut results = slots(&plan, "detail ground visible water distant coated")?;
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
    writeln!(out, "}};\n}}")?;
    Ok(())
}
