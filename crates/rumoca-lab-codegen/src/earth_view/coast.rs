// SPDX-License-Identifier: Apache-2.0
//! Project the island shore, wet sand and wind-sea crests onto the live ocean textures.
use crate::{
    Outputs, materials,
    models::{MATERIAL_PLAN, material},
};
use anyhow::{Context, Result};
use rumoca_compile::Session;
use std::{collections::BTreeMap, fmt::Write};

const CYCLE: &[&str] = &[
    "Amplitude",
    "BoreDuration",
    "BoreTravel",
    "CoastalPacket",
    "BreakerSize",
    "LipOrigin",
    "TransectUV",
    "ShoreBounds",
    "Transect",
    "BoreSurface",
    "WindShoulder",
    "WindRise",
];
const WASH: &[&str] = &[
    "SheetDirection",
    "SheetMotion",
    "SheetVertex",
    "SheetGrain",
    "SheetCoverage",
    "SheetDrain",
    "SheetCover",
    "SheetSky",
    "SheetPixel",
    "RockVertex",
    "RockGrain",
    "RockPixel",
];
const CREST: &[&str] = &[
    "BreakAxis",
    "BreakFrame",
    "BreakSection",
    "BreakLaunch",
    "BreakPoint",
    "BreakDrop",
    "DropPixel",
    "FoldSeam",
];
const SPILL: &[&str] = &[
    "WindCell",
    "WindStrip",
    "WindWindow",
    "WindArc",
    "WindTap",
    "WindPeak",
    "WindFrame",
    "WindLaunch",
    "WindPoint",
    "WindDrop",
];

pub(super) fn generate(
    session: &mut Session,
    outputs: &Outputs,
    stages: &minijinja::Environment<'_>,
    out: &mut String,
) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode material plan")?;
    let mut kernels = BTreeMap::new();
    for (package, names) in [
        ("CoastCycle", CYCLE),
        ("CoastWash", WASH),
        ("CoastCrest", CREST),
        ("WindSpill", SPILL),
    ] {
        for &name in names {
            let class = format!("Rumoca.Rendering.{package}.{name}");
            let (plan, inputs, fields) = material(session, &class, path)?;
            let code = materials::emit(&plan, &format!("coast{name}"), &inputs, &fields, false)
                .with_context(|| class)?;
            kernels.insert(name, code);
        }
    }
    let cycle = rumoca_adapter_threejs::COAST_CYCLE;
    let wash = rumoca_adapter_threejs::COAST_WASH;
    let crest = rumoca_adapter_threejs::COAST_CREST;
    let mut bindings = BTreeMap::new();
    for (stage, source) in [
        ("cycle", cycle),
        ("rise", cycle),
        ("washVertex", wash),
        ("washFragment", wash),
        ("rockVertex", wash),
        ("rockFragment", wash),
        ("fold", crest),
        ("spray", crest),
        ("breaker", crest),
        ("spill", crest),
    ] {
        let shader = stages
            .render_str(source, minijinja::context!(stage, kernels))
            .with_context(|| format!("coast binding {stage}"))?;
        anyhow::ensure!(!shader.trim().is_empty(), "missing coast binding {stage}");
        bindings.insert(stage, shader);
    }
    writeln!(
        out,
        "export const CoastalStages = {};",
        serde_json::to_string(&bindings)?
    )?;
    stern_track(session, path, out)
}

/// Resolve the math bindings once. The inner raster loop consumes a scalar
/// directly so drawing one texel never constructs an object or an array.
fn stern_track(session: &mut Session, path: &str, out: &mut String) -> Result<()> {
    writeln!(out, "export const sternTrack = (() => {{")?;
    writeln!(out, "  return {{")?;
    for model in [
        "Continuous",
        "Contact",
        "Spread",
        "Shoulders",
        "Course",
        "Spray",
        "Segment",
        "Extent",
        "Bounds",
        "Pixel",
    ] {
        let class = format!("Rumoca.Rendering.SternTrack.{model}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        super::probe_method(
            out,
            &class,
            &model.to_ascii_lowercase(),
            &plan,
            &inputs,
            &fields,
        )?;
    }
    writeln!(out, "  }};\n}})();")?;
    Ok(())
}
