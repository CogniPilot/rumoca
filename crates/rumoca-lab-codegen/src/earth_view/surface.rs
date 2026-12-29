// SPDX-License-Identifier: Apache-2.0
//! Project the ocean sampling passes from the same typed material kernels.
use crate::{
    Outputs, materials,
    models::{MATERIAL_PLAN, material},
};
use anyhow::{Context, Result};
use rumoca_compile::Session;

const PROBES: &[&str] = &[
    "WakeWindow",
    "SwellPhase",
    "LocalAxes",
    "HarborGain",
    "Exposure",
    "SurfaceLevel",
    "WindMode",
    "WaveDetail",
    "Lift",
];
const GRID: &[&str] = &[
    "SwimmerTap",
    "FinTrace",
    "BowMargin",
    "Slope",
    "Precipitation",
    "Streak",
    "CloudLight",
];
const FOAM: &[&str] = &[
    "PatchUV",
    "PatchSample",
    "FoamWind",
    "WaveGroup",
    "GroupDetail",
    "GroupCrossing",
    "HistorySpread",
    "FilmTexel",
    "Sheet",
    "Packet",
    "Compression",
    "Spill",
    "Advection",
    "Persistence",
    "Deposit",
    "Coverage",
    "Gradient",
];

const OPTICS: &[&str] = &[
    "MeshWeight",
    "BreakerTilt",
    "WindStreak",
    "RippleSlope",
    "CapWindow",
    "CapSample",
    "CrossChop",
    "RollingFace",
    "SkyProbe",
    "SkyReturn",
    "SunShadow",
    "Horizon",
    "Wind",
    "Scattering",
    "Transmission",
    "MirrorProbe",
    "MirrorHit",
    "MirrorCoverage",
    "MirrorFilter",
    "TransmissionSample",
    "TransmissionKernel",
    "AirRay",
    "DrySurface",
    "BubbleLayer",
    "BottomPaths",
    "RefractionPath",
    "WetEdge",
    "RefractionSlope",
    "RefractionHit",
    "Refill",
    "LampGlare",
    "Port",
    "WhalerEdge",
    "WhalerEnvelope",
    "WhalerMask",
    "TransmissionBlur",
    "NearBody",
    "Aeration",
    "UnderSurface",
    "Facets",
    "Column",
    "Shallows",
    "SeaBed",
    "ViewFog",
];
const FILM: &[&str] = &[
    "CrestSample",
    "ShoreWash",
    "PierWash",
    "Specular",
    "Lighting",
    "WhiteWater",
    "Ridge",
    "Residue",
    "BowWash",
    "BowGrain",
    "SternEddy",
    "Bow",
    "Trail",
    "Stern",
    "Fold",
    "FoamLight",
];

pub(super) fn generate(session: &mut Session, outputs: &Outputs, out: &mut String) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode material plan")?;
    let mut stages = minijinja::Environment::new();
    stages.set_undefined_behavior(minijinja::UndefinedBehavior::Strict);
    out.push_str("export const oceanProbe = {\n");
    for &name in PROBES {
        let class = format!("Rumoca.Rendering.OceanMesh.{name}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        super::probe_method(out, &class, name, &plan, &inputs, &fields)?;
        stages.add_global(
            name,
            materials::emit(&plan, &format!("bay{name}"), &inputs, &fields, false)?,
        );
    }
    for name in ["ShortPhase", "Encode", "Decode"] {
        let class = format!("Rumoca.Rendering.SeaSample.{name}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        super::probe_method(out, &class, name, &plan, &inputs, &fields)?;
    }
    out.push_str("};\n");
    for (package, models) in [
        ("SeaSample", ["Spectrum", "Tile"].as_slice()),
        ("OceanMesh", GRID),
        ("Whitecap", FOAM),
        ("OceanFinish", OPTICS),
        ("SeaFilm", FILM),
    ] {
        for &name in models {
            let class = format!("Rumoca.Rendering.{package}.{name}");
            let (plan, inputs, fields) = material(session, &class, path)?;
            let code = materials::emit(&plan, &format!("bay{name}"), &inputs, &fields, false)?;
            stages.add_global(name, code);
        }
    }
    let grid = rumoca_adapter_threejs::OCEAN_GRID;
    out.push_str(&stages.render_str(grid, ())?);
    out.push_str(&stages.render_str(rumoca_adapter_threejs::OCEAN_FINISH, ())?);
    Ok(())
}
