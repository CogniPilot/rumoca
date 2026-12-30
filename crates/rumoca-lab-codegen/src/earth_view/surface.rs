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
    "WindMode",
    "WaveDetail",
    "Lift",
];
const GRID: &[&str] = &[
    "SwimmerTap",
    "SwimmerSample",
    "FinTrace",
    "BowFoamTap",
    "BowCoverage",
    "SurfaceGradient",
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
    "ModePhase",
    "ContactWindow",
    "ContactFilm",
    "PacketAt",
    "Compression",
    "CrestWindow",
    "CrestCurvature",
    "Spill",
    "HistoryUV",
    "HistoryWindow",
    "Persistence",
    "EntryDeposit",
    "FilmPixel",
];

const OPTICS: &[&str] = &[
    "BreakerTilt",
    "WindStreak",
    "WrinkleTap",
    "RippleSlope",
    "FoamTravel",
    "FoamSwirl",
    "CapWindow",
    "CapSample",
    "CrossChop",
    "CrossTap",
    "RollingFace",
    "SkyProbe",
    "SkyLevel",
    "SkyReturn",
    "SunShadow",
    "Horizon",
    "Wind",
    "Scattering",
    "CaptureDepth",
    "CaptureRay",
    "CaptureClip",
    "MirrorPoint",
    "MirrorTap",
    "MirrorFootprint",
    "MirrorReturn",
    "CaptureAxis",
    "CaptureLine",
    "CaptureRange",
    "TransmissionTap",
    "RefractionBend",
    "TransmissionSpread",
    "WetSample",
    "CaptureBlend",
    "MirrorProbe",
    "MirrorHit",
    "MirrorCoverage",
    "TransmissionSample",
    "AirRay",
    "DrySurface",
    "BubbleLayer",
    "BottomPaths",
    "RefractionPath",
    "RefractionHit",
    "RefillRequest",
    "LampGlare",
    "Port",
    "WhalerEdge",
    "WhalerEnvelope",
    "WhalerMask",
    "NearBody",
    "AerationTap",
    "Aeration",
    "UnderSurface",
    "Facets",
    "Column",
    "Shallows",
    "SeaBed",
    "ViewFog",
];
const FILM: &[&str] = &[
    "SternWindow",
    "SternGrain",
    "CrestCurl",
    "CrestLace",
    "ResidueGrain",
    "BowDrift",
    "BowShear",
    "TrailGrain",
    "PierOpacity",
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
    for name in ["ShortPhase", "Encode", "Decode", "PackedSample"] {
        let class = format!("Rumoca.Rendering.SeaSample.{name}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        super::probe_method(out, &class, name, &plan, &inputs, &fields)?;
    }
    for (package, models, probe) in [
        ("OceanMesh", PROBES, true),
        ("WaterQuery", &["PeriodicCell"], true),
        (
            "SeaSample",
            &["VesselPatch", "GridElevations", "HarborWave"],
            true,
        ),
        ("SeaSample", &["Spectrum", "Tile"], false),
        ("OceanMesh", GRID, false),
        ("Whitecap", FOAM, false),
        ("OceanFinish", &["MeshWeight"], false),
        ("OceanFinish", OPTICS, false),
        ("SeaFilm", FILM, false),
    ] {
        for &name in models {
            let class = format!("Rumoca.Rendering.{package}.{name}");
            let (plan, inputs, fields) = material(session, &class, path)?;
            if probe {
                super::probe_method(out, &class, name, &plan, &inputs, &fields)?;
            }
            let code = materials::emit(&plan, &format!("bay{name}"), &inputs, &fields, false)?;
            rumoca_adapter_threejs::bind_ocean_kernel(&mut stages, name, &inputs, &fields, code)?;
        }
    }
    out.push_str("};\n");
    rumoca_adapter_threejs::ocean_stages(&stages, out, OPTICS, FILM)
}
