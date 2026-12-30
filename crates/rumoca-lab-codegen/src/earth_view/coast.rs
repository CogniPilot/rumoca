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
    "Profile",
    "TransectUV",
    "ShoreBounds",
    "Transect",
    "BoreSurface",
    "WindShoulder",
    "WindRise",
];
const WASH: &[&str] = &[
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
            kernels.insert(name, (inputs, fields, code));
        }
    }
    let bindings = rumoca_adapter_threejs::coastal_stages(stages, kernels)?;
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
