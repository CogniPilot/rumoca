use crate::{Host, Outputs, materials};
use anyhow::{Context, Result, ensure};
use rumoca::{CompilationResult, render_target_files};
use rumoca_compile::Session;
use rumoca_core::Causality;
use std::{fmt::Write, fs, path::Path};

const VIEW: &[(&str, &str)] = &[
    ("Rumoca.Audio.LandscapeCell", "audio/landscape_cell"),
    ("Rumoca.Audio.LandscapeMix", "audio/landscape_mix"),
    ("Rumoca.Rendering.SurfaceDetail.TreeBend", "scene/tree_bend"),
    (
        "Rumoca.Rendering.SurfaceDetail.TreeRange",
        "scene/tree_range",
    ),
    (
        "Rumoca.Rendering.SurfaceDetail.RoomSource",
        "scene/room_source",
    ),
    (
        "Rumoca.Rendering.CityFinish.RoomLighting",
        "scene/room_lighting",
    ),
    ("Rumoca.Audio.CueGate", "audio/cue_gate"),
    ("Rumoca.Audio.CueCurve", "audio/cue_curve"),
    ("Rumoca.Audio.CueTransition", "audio/cue_transition"),
    (
        "Rumoca.Audio.ListenerProjection",
        "audio/listener_projection",
    ),
    ("Rumoca.Audio.CueMix", "audio/cue_mix"),
    ("Rumoca.Audio.CueEnvelope", "audio/cue_envelope"),
    ("Rumoca.Audio.RadioPitch", "audio/radio_pitch"),
    ("Rumoca.Audio.RadioWindow", "audio/radio_window"),
    ("Rumoca.Audio.RadioReceiver", "audio/radio_receiver"),
    ("Rumoca.Rendering.RemoteDetail", "scene/remote_detail"),
    ("Rumoca.Rendering.PartDetail", "scene/part_detail"),
    ("Rumoca.Rendering.GroundView.Layout", "scene/ground_layout"),
    ("Rumoca.Rendering.GroundView.Stripe", "scene/ground_stripe"),
    ("Rumoca.Rendering.GroundView.Paint", "scene/ground_paint"),
    ("Rumoca.Rendering.Turf.Window", "scene/turf_window"),
    ("Rumoca.Rendering.Turf.Plant", "scene/turf_plant"),
    ("Rumoca.Rendering.Turf.Blade", "scene/turf_blade"),
    (
        "Rumoca.Rendering.WorldTiles.ShoreBounds",
        "scene/shore_bounds",
    ),
    ("Rumoca.Rendering.WorldTiles.ShoreCell", "scene/shore_cell"),
    (
        "Rumoca.Rendering.WorldTiles.ShoreContact",
        "scene/shore_contact",
    ),
    ("Rumoca.Rendering.SceneFrame.Direction", "scene/direction"),
    ("Rumoca.Rendering.DuelCamera", "scene/duel_camera"),
    ("Rumoca.Rendering.ViewDepth", "scene/view_depth"),
    (
        "Rumoca.Rendering.OceanDome.ReflectionCapture",
        "scene/reflection_capture",
    ),
    (
        "Rumoca.Rendering.OceanDome.ReflectionKey",
        "scene/reflection_key",
    ),
    ("Rumoca.Rendering.RasterLamp", "scene/raster_lamp"),
    ("Rumoca.Rendering.RasterLighting", "scene/raster_lighting"),
    ("Rumoca.Rendering.JetView", "scene/jet_view"),
    ("Rumoca.Rendering.ViewMarker", "scene/view_marker"),
    ("Rumoca.GUI.FrameRate", "scene/frame_rate"),
    ("Rumoca.GUI.Session.Stick", "actions/stick"),
    ("Rumoca.GUI.Session.Controller", "actions/controller"),
    ("Rumoca.GUI.Session.Bearing", "actions/bearing"),
    ("Rumoca.Weather.Timeline.WindSample", "actions/wind_sample"),
    (
        "Rumoca.Weather.Timeline.SurfaceStore",
        "scene/surface_store",
    ),
    ("Rumoca.Weather.Timeline.Season", "scene/season"),
    ("Rumoca.GUI.Session.WindSetting", "actions/wind_setting"),
    ("Rumoca.GUI.Session.ControlFace", "actions/control_face"),
    ("Rumoca.GUI.Session.EffectsLevel", "actions/effects_level"),
    ("Rumoca.GUI.Session.SceneSurface", "actions/scene_surface"),
    ("Rumoca.GUI.Session.ReadoutScale", "actions/readout_scale"),
    ("Rumoca.GUI.Session.AxisCommand", "actions/axis_command"),
    ("Rumoca.GUI.Session.ChoiceChange", "actions/choice_change"),
    (
        "Rumoca.GUI.Session.DrawerTransition",
        "actions/drawer_transition",
    ),
    ("Rumoca.GUI.Session.SwitchDisplay", "actions/switch_display"),
    ("Rumoca.GUI.Session.ChoiceAccess", "actions/choice_access"),
    ("Rumoca.GUI.Session.ChoiceAdvance", "actions/choice_advance"),
    ("Rumoca.GUI.Session.SelectorStep", "actions/selector_step"),
    (
        "Rumoca.GUI.Session.TransmitterStick",
        "actions/transmitter_stick",
    ),
    ("Rumoca.GUI.Session.Relaunch", "actions/relaunch"),
    ("Rumoca.GUI.Session.WaveScope", "actions/wave_scope"),
    (
        "Rumoca.GUI.Session.InspectionMode",
        "actions/inspection_mode",
    ),
    ("Rumoca.GUI.Session.CloudTravel", "earth/cloud_travel"),
    ("Rumoca.GUI.Session.SkyStyle", "earth/sky_style"),
    (
        "Rumoca.Weather.Timeline.ForecastClock",
        "earth/forecast_clock",
    ),
    (
        "Rumoca.Weather.Timeline.ForecastSource",
        "earth/forecast_source",
    ),
    (
        "Rumoca.Weather.Timeline.ForecastFields",
        "scene/forecast_fields",
    ),
    (
        "Rumoca.Weather.Timeline.ForecastFrame",
        "scene/forecast_frame",
    ),
    (
        "Rumoca.Weather.Timeline.ForecastEdit",
        "scene/forecast_edit",
    ),
    ("Rumoca.Rendering.VisorView", "scene/visor_view"),
    ("Rumoca.Rendering.DisplayFrame", "scene/display_frame"),
    ("Rumoca.Rendering.DisplayCamera", "scene/display_camera"),
    ("Rumoca.Rendering.DisplayChart", "scene/display_chart"),
    ("Rumoca.Rendering.DisplayPoint", "scene/display_point"),
    ("Rumoca.Rendering.ViewFrustum", "scene/view_frustum"),
    ("Rumoca.Rendering.RayCoverage.Grid", "scene/ray_grid"),
    ("Rumoca.Rendering.RayCoverage.Segment", "scene/ray_segment"),
    ("Rumoca.Rendering.RayCoverage.Span", "scene/ray_span"),
    (
        "Rumoca.Rendering.RayCoverage.Selection",
        "scene/ray_selection",
    ),
    (
        "Rumoca.Rendering.RayCoverage.Admission",
        "scene/ray_admission",
    ),
    ("Rumoca.Rendering.RayCoverage.Finish", "scene/ray_finish"),
    (
        "Rumoca.Rendering.RayCoverage.NormalCode",
        "scene/ray_normalcode",
    ),
    ("Rumoca.Weather.LocalSky", "earth/frame"),
    ("Rumoca.Weather.PlanetQuery", "earth/planet"),
    ("Rumoca.Weather.Sample", "earth/sample"),
    ("Rumoca.Astronomy.CatalogStar", "earth/star"),
    ("Rumoca.Rendering.LampProfile", "earth/lamp"),
    ("Rumoca.Rendering.LampView.BeamPose", "earth/beam_pose"),
    ("Rumoca.Rendering.LampView.LensPower", "earth/lens_power"),
    (
        "Rumoca.Rendering.LampView.RoadSignals",
        "earth/road_signals",
    ),
    ("Rumoca.Rendering.LampView.RoadOptics", "earth/road_optics"),
    ("Rumoca.Rendering.LampView.Glow", "earth/lamp_glow"),
    ("Rumoca.Astronomy.PlanetFlux", "earth/flux"),
    ("Rumoca.Weather.Illumination", "earth/light"),
    ("Rumoca.Rendering.Volume.Variate", "earth/variate"),
    ("Rumoca.Rendering.EarthOptics.Exposure", "earth/exposure"),
    ("Rumoca.Rendering.WaterGrid", "earth/water_grid"),
    ("Rumoca.Rendering.WaterQuery.WaterCell", "earth/water_cell"),
    ("Rumoca.Rendering.WaterPatch", "earth/water_patch"),
    ("Rumoca.Rendering.BoundWake", "earth/bound_wake"),
    ("Rumoca.Rendering.HullRelease", "earth/hull_release"),
    ("Rumoca.Rendering.WakeSource", "earth/wake_source"),
    ("Rumoca.Rendering.WakeContours", "earth/wake_contours"),
    ("Rumoca.Rendering.ParticleSample", "traffic/particle"),
    ("Rumoca.Rendering.ParticleMotion", "traffic/particle_motion"),
    (
        "Rumoca.Rendering.FlightMaterial.Emission",
        "traffic/emission",
    ),
    ("Rumoca.Rendering.BreakupView", "traffic/breakup_view"),
    ("Rumoca.Rendering.SceneOffset", "traffic/scene_offset"),
    ("Rumoca.Rendering.WakeSample", "traffic/wake_sample"),
    ("Rumoca.Rendering.ImpactView", "traffic/impact_view"),
    ("Rumoca.Rendering.CassetteTransport", "deck/cassette"),
    ("Rumoca.Rendering.PanelLighting", "deck/lighting"),
    ("RumPakStd.Entities.Hobie16.MastSkin", "paths/mast_skin"),
    ("RumPakStd.Entities.Hobie16.SheetCurve", "paths/sheet_curve"),
    ("RumPakStd.Entities.F16.CircuitPilot", "traffic/pilot"),
    ("RumPakStd.Entities.F16.FlightTracking", "traffic/tracking"),
    ("RumPakStd.Entities.F16.FlightDirector", "traffic/director"),
    ("RumPakStd.Entities.F16.FlightReport", "traffic/report"),
    ("RumPakStd.Entities.F16.FleetClock", "traffic/fleet_clock"),
    (
        "RumPakStd.Entities.F16.FleetDeadline",
        "traffic/fleet_deadline",
    ),
    (
        "RumPakStd.Entities.F16.FleetObservation",
        "traffic/fleet_observation",
    ),
    (
        "RumPakStd.Entities.F16.FleetComponent",
        "traffic/fleet_component",
    ),
    ("RumPakStd.Entities.F16.FleetMount", "traffic/fleet_mount"),
    ("RumPakStd.Entities.F16.FleetPiece", "traffic/fleet_piece"),
    (
        "RumPakStd.Entities.F16.RadioAdmission",
        "traffic/radio_admission",
    ),
    (
        "RumPakStd.Entities.F16.RadioValidity",
        "traffic/radio_validity",
    ),
    (
        "RumPakStd.Entities.F16.ImpactSelection",
        "traffic/impact_selection",
    ),
    ("RumPakStd.Systems.AirMatchPilot", "traffic/air_match"),
    ("RumPakStd.Entities.F16.ArcadeMotion", "traffic/motion"),
    ("RumPakStd.Entities.F16.ArcadeImpact", "traffic/impact"),
];

const LEVEL_OF_DETAIL: (&str, &str, &str) = (
    "Rumoca.Rendering.LevelOfDetail",
    "view-function",
    "level-of-detail",
);

const WEB_FUNCTIONS: &[(&str, &str, &str)] = &[
    LEVEL_OF_DETAIL,
    (
        "RumPakStd.Entities.AgibotA3Ultra.Visor",
        "display-distance",
        "agibot-visor",
    ),
    (
        "RumPakStd.Worlds.MovingCompany.ReplayAudioFrame",
        "view-signals",
        "carry/replay-audio",
    ),
];

const SHADERS: &[(&str, &str)] = &[
    ("Surface", "surface"),
    ("RayTriangle", "ray-triangle"),
    ("OceanEnvironment", "ocean"),
    ("OceanSky", "sky"),
];

pub(crate) const SHADERS_DIR: &str = "packages/lab/generated/shaders";
pub(crate) const MATERIAL_PLAN: &str = "crates/rumoca-lab-codegen/targets/material-plan";

fn checked(session: &mut Session, model: &str) -> Result<CompilationResult> {
    let (result, resolved) = session
        .compile_model_strict_once(model)
        .map_err(|report| anyhow::anyhow!("{}: {}", model, report.failure_summary(6)))?
        .into_parts();
    Ok(CompilationResult::new(
        result.dae,
        result.balance_detail,
        result.flat,
        resolved,
    ))
}

pub(crate) fn compile(session: &mut Session, model: &str, target: &str) -> Result<String> {
    render_one(&checked(session, model)?, model, target)
}

/// Compile an isolated Modelica source into the standard Rust ODE target.
pub fn rust_ode(source: &Path, model: &str) -> Result<String> {
    let mut session = Session::default();
    load(&mut session, source)?;
    compile(&mut session, model, "rust-ode")
}

fn scalar_channels<'a>(
    compilation: &'a CompilationResult,
    model: &str,
) -> Result<(Vec<&'a str>, Vec<&'a str>)> {
    let mut inputs = Vec::new();
    let mut fields = Vec::new();
    for (key, variable) in &compilation.flat.variables {
        // A nested component has its own ports. Only the enclosing model's
        // scalar interface is visible to the caller.
        if key.as_str().contains('.') {
            continue;
        }
        let names = match variable.causality {
            Causality::Input(_) => &mut inputs,
            Causality::Output(_) => &mut fields,
            _ => continue,
        };
        ensure!(variable.dims.is_empty(), "{model}.{key} must be scalar");
        names.push(key.as_str());
    }
    Ok((inputs, fields))
}

pub(crate) fn material(
    session: &mut Session,
    model: &str,
    target: &str,
) -> Result<(serde_json::Value, String, String)> {
    let compiled = checked(session, model)?;
    let (inputs, fields) = scalar_channels(&compiled, model)?;
    let plan = render_one(&compiled, model, target)?;
    Ok((
        serde_json::from_str(&plan)?,
        inputs.join(" "),
        fields.join(" "),
    ))
}

fn render_one(compilation: &CompilationResult, model: &str, target: &str) -> Result<String> {
    let mut files = render_target_files(compilation, model, target, None)
        .with_context(|| format!("render {model} for {target}"))?;
    ensure!(
        files.len() == 1,
        "Expected a single {target} file for {model}"
    );
    Ok(files.remove(0).content)
}

fn evaluator(session: &mut Session, outputs: &Outputs, model: &str, file: &str) -> Result<()> {
    kernel(&checked(session, model)?, outputs, model, file)
}

fn kernel(
    compilation: &CompilationResult,
    outputs: &Outputs,
    model: &str,
    file: &str,
) -> Result<()> {
    let source = render_one(compilation, model, "rust-ode")?;
    // include! requires the module's attributes on its declaration.
    let source = source
        .trim_start()
        .strip_prefix("#![allow(dead_code, non_snake_case)]")
        .unwrap_or(&source);
    outputs.write(file, source)
}

fn display_instruments() -> impl Iterator<Item = (String, &'static str, &'static str)> {
    let instruments = [
        "HeadingStrip",
        "HeadingMark",
        "VerticalStrip",
        "VerticalMark",
        "PitchMark",
        "BankPoint",
        "AttitudeMark",
        "ApproachBars",
        "Velocity",
        "ChartFrame",
        "ChartDistance",
        "RosePoint",
        "ChartContact",
        "StoreStatus",
        "ConditionBar",
        "RimKey",
        "NumberValue",
        "ConsoleRow",
        "ConsoleKnob",
        "DisplayLayer",
        "PanelAddress",
        "PanelGesture",
        "PanelPointer",
        "TowerExchange",
        "KeyTravel",
        "HelmetReference",
        "ReferenceBox",
        "HelmetContact",
        "HelmetFrame",
        "HelmetMarker",
        "SightLabel",
        "StrokeStyle",
    ];
    let cockpit = instruments.into_iter().map(|name| ("Instruments", name));
    let chart = crate::gui::CHART
        .iter()
        .copied()
        .chain([
            "MapMovingRunway",
            "MapRotated",
            "MapDash",
            "MapTag",
            "MapCircle",
            "MapName",
            "MapTrack",
            "MapScore",
        ])
        .map(|name| ("Chart", name));
    let inspection = crate::gui::INSPECTION
        .iter()
        .map(|&name| ("Inspection", name));
    cockpit
        .chain(chart)
        .chain(inspection)
        .map(|(package, name)| (format!("Rumoca.GUI.{package}.{name}"), name, "f32"))
}

// Emit named, statically checked bindings from the same component declarations
// used to lower each instrument. Host code does not depend on Solve slot order.
fn instruments(session: &mut Session, outputs: &Outputs) -> Result<()> {
    const DIR: &str = "crates/rumoca-lab/src/deck/generated";
    load(session, &outputs.root.join("modelica/Rumoca/GUI/Chart.mo"))?;
    load(
        session,
        &outputs.root.join("modelica/Rumoca/GUI/Inspection.mo"),
    )?;
    let mut bindings = String::new();
    // Event identifiers and committed clock differences retain full precision.
    let audio = crate::flight::MATCH_AUDIO.iter().map(|&name| {
        (
            format!("RumPakStd.Entities.F16.MatchAudio.{name}"),
            name,
            "f64",
        )
    });
    load(
        session,
        &outputs.root.join("modelica/Rumoca/GUI/Performance.mo"),
    )?;
    load(
        session,
        &outputs.root.join("modelica/Rumoca/GUI/Playback.mo"),
    )?;
    let timing = crate::gui::TIMING
        .iter()
        .map(|&name| (format!("Rumoca.GUI.Performance.{name}"), name, "f64"))
        .chain([(
            "Rumoca.GUI.Playback.ShaftExposure".to_owned(),
            "ShaftExposure",
            "f64",
        )]);
    let combat = crate::flight::COMBAT_VIEW.iter().map(|&name| {
        (
            format!("Rumoca.Rendering.FlightPresentation.{name}"),
            name,
            "f64",
        )
    });
    let fleet = crate::flight::FLEET_SETUP.iter().map(|&name| {
        (
            format!("RumPakStd.Entities.F16.FleetSetup.{name}"),
            name,
            "f64",
        )
    });
    load(
        session,
        &outputs.root.join("modelica/Rumoca/GUI/Placement.mo"),
    )?;
    let placement = crate::gui::PLACEMENT
        .iter()
        .map(|&name| (format!("Rumoca.GUI.Placement.{name}"), name, "f64"));
    let commands = crate::gui::COMMANDS
        .iter()
        .map(|&name| (format!("Rumoca.GUI.Session.{name}"), name, "f64"));
    for (model, name, real) in display_instruments()
        .chain(audio)
        .chain(timing)
        .chain(combat)
        .chain(fleet)
        .chain(placement)
        .chain(commands)
    {
        let compilation = checked(session, &model)?;
        let (inputs, fields) = scalar_channels(&compilation, &model)?;
        let args = inputs.join(", ");
        let result = fields.join(", ");
        writeln!(
            bindings,
            "instrument!({name}, [{args}], [{result}], {real});"
        )?;
        kernel(&compilation, outputs, &model, &format!("{DIR}/{name}.rs"))?;
    }
    bindings.push_str(&crate::gui::scenario::native());
    outputs.write(&format!("{DIR}/instruments.rs"), bindings)
}

pub(super) fn load(session: &mut Session, path: &Path) -> Result<()> {
    let source = fs::read_to_string(path).with_context(|| path.display().to_string())?;
    session.add_document(&path.to_string_lossy(), &source)
}

// These scalar presentation models use only Modelica built-ins. Compiling
// them must not require a network download or an installed MSL.
fn renderer_models(outputs: &Outputs) -> Result<Session> {
    let mut session = Session::default();
    let root = outputs.root.join("modelica/Rumoca");
    for package in ["Astronomy", "Weather", "Geodesy", "Rendering"] {
        let mut sources = fs::read_dir(root.join(package))?
            .map(|entry| entry.map(|file| file.path()))
            .collect::<std::io::Result<Vec<_>>>()?;
        sources.sort();
        for file in sources {
            if file.extension().is_some_and(|ext| ext == "mo") {
                load(&mut session, &file)?;
            }
        }
    }
    for file in ["BowWavePatch.mo", "SurfaceHullWake.mo"] {
        load(&mut session, &root.join("Marine/Environment").join(file))?;
    }
    load(&mut session, &root.join("Marine/Sailing/hangingLine.mo"))?;
    load(&mut session, &root.join("Marine/Sailing/SailPlan.mo"))?;
    load(&mut session, &root.join("Marine/Sailing/Trampoline.mo"))?;
    load(&mut session, &root.join("Marine/Harbor/LandingHeave.mo"))?;
    load(&mut session, &root.join("Marine/Harbor/BedGrid.mo"))?;
    if outputs.includes(Host::WebGpu) || outputs.includes(Host::Bevy) {
        load(
            &mut session,
            &root.join("Marine/Sailing/CruiserGeometry.mo"),
        )?;
        let cruiser = outputs
            .root
            .join("modelica/packs/RumPakStd/Entities/SeaRaySundancer320");
        load(&mut session, &cruiser.join("Rig.mo"))?;
    }
    load(&mut session, &root.join("Atmosphere/Earth/PlanetAir.mo"))?;
    Ok(session)
}

fn source_models(outputs: &Outputs) -> Result<Session> {
    let mut session = renderer_models(outputs)?;
    let root = outputs.root.join("modelica/Rumoca");
    load(&mut session, &root.join("Audio/package.mo"))?;
    load(&mut session, &root.join("GUI/FrameRate.mo"))?;
    load(&mut session, &root.join("GUI/Session.mo"))?;
    if outputs.includes(Host::Web) {
        load(
            &mut session,
            &outputs
                .root
                .join("modelica/packs/RumPakStd/Entities/F16/FlightExercise.mo"),
        )?;
        load(&mut session, &root.join("Marine/Sailing/RaceControl.mo"))?;
        let harbor = outputs
            .root
            .join("modelica/packs/RumPakStd/Worlds/Ocean/Harbor");
        for model in ["RaceCourses", "Patrol", "AirTaxi", "BoardwalkPatrol"] {
            load(&mut session, &harbor.join(format!("{model}.mo")))?;
        }
    }
    if outputs.includes(Host::Web) {
        load(&mut session, &root.join("Marine/Harbor/PortLift.mo"))?;
        crate::island::load_walkway(&mut session, &outputs.root)?;
        let entities = outputs.root.join("modelica/packs/RumPakStd/Entities");
        load(&mut session, &entities.join("Hobie16/Rigging.mo"))?;
        let sub = entities.join("Piccard");
        load(&mut session, &sub.join("PiccardSolids.mo"))?;
        load(&mut session, &sub.join("Breach.mo"))?;
    }
    if outputs.includes(Host::Web) || outputs.includes(Host::View) {
        load(
            &mut session,
            &outputs
                .root
                .join("modelica/packs/RumPakStd/Worlds/PurdueAirport/Tower.mo"),
        )?;
        load(&mut session, &root.join("GUI/Instruments.mo"))?;
    }
    let aircraft = outputs.root.join("modelica/packs/RumPakStd/Entities/F16");
    load(&mut session, &aircraft.join("package.mo"))?;
    load(&mut session, &aircraft.join("Rig.mo"))?;
    if outputs.includes(Host::Web) || outputs.includes(Host::View) {
        load(&mut session, &aircraft.join("FleetSetup.mo"))?;
        load(&mut session, &aircraft.join("RadioVoice.mo"))?;
        load(&mut session, &aircraft.join("MatchAudio.mo"))?;
    }
    if outputs.includes(Host::Web) {
        load(&mut session, &aircraft.join("FleetBatches.mo"))?;
        load_pack_model(
            outputs,
            &mut session,
            "RumPakStd.Worlds.MovingCompany.ReplayAudio",
        )?;
    }
    let mut models = VIEW.iter().map(|&(name, _)| name).collect::<Vec<_>>();
    if outputs.includes(Host::Web) {
        models.extend(WEB_FUNCTIONS.iter().map(|&(name, _, _)| name));
    }
    for name in models {
        load_pack_model(outputs, &mut session, name)?;
    }
    Ok(session)
}

fn web_kernel(stages: &mut minijinja::Environment<'_>, file: &str, source: &str) {
    let (name, prefix) = match file {
        "sky" => ("oceanClearSky", "sky_"),
        "ocean" => ("environment", "environment_"),
        _ => return,
    };
    stages.add_global(name, source.replace("rumoca_", prefix));
}

pub(super) fn renderer_only(outputs: &Outputs) -> Result<()> {
    let mut session = renderer_models(outputs)?;
    crate::display::render(&mut session, outputs)?;
    renderer(&mut session, outputs)
}

fn renderer(session: &mut Session, outputs: &Outputs) -> Result<()> {
    let target = outputs
        .root
        .join("crates/rumoca-lab-codegen/targets/wgsl-function");
    let name = target.to_str().context("non-Unicode shader target")?;
    let mut stages = minijinja::Environment::new();
    crate::viewport::render(session, outputs, name, &mut stages)?;
    for (model, file) in SHADERS {
        let source = compile(session, &format!("Rumoca.Rendering.{model}"), name)?;
        if matches!(*file, "surface" | "ray-triangle") {
            outputs.write(&format!("{SHADERS_DIR}/{file}.wgsl"), &source)?;
        }
        if outputs.includes(Host::WebGpu) {
            web_kernel(&mut stages, file, &source);
        }
        if outputs.includes(Host::Bevy) {
            let prefix = match *file {
                "sky" => "sky",
                "ray-triangle" => "triangle",
                _ => continue,
            };
            stages.add_global(prefix, source.replace("rumoca_", &format!("{prefix}_")));
        }
    }
    materials::render(session, outputs, stages)
}

fn load_pack_model(outputs: &Outputs, session: &mut Session, name: &str) -> Result<()> {
    if name.starts_with("RumPakStd.") {
        let file = outputs
            .root
            .join("modelica/packs")
            .join(name.replace('.', "/"))
            .with_extension("mo");
        load(session, &file)?;
    }
    Ok(())
}

fn web_function(
    session: &mut Session,
    outputs: &Outputs,
    (model, target, file): (&str, &str, &str),
) -> Result<()> {
    let path = outputs
        .root
        .join("crates/rumoca-lab-codegen/targets")
        .join(target);
    let source = compile(
        session,
        model,
        path.to_str().context("non-Unicode view target")?,
    )?;
    outputs.write(&format!("packages/lab/viewer/{file}.mjs"), source)
}

pub(super) fn training_only(outputs: &Outputs) -> Result<()> {
    let mut session = Session::default();
    let root = outputs.root.join("modelica/Rumoca/Rendering");
    load(&mut session, &root.join("LevelOfDetail.mo"))?;
    load(&mut session, &root.join("SurfaceDetail.mo"))?;
    for &(package, _) in crate::preview::STUDIO {
        load(&mut session, &root.join(format!("{package}.mo")))?;
    }
    load_pack_model(
        outputs,
        &mut session,
        "RumPakStd.Worlds.MovingCompany.ReplayAudio",
    )?;
    for &function in WEB_FUNCTIONS {
        load_pack_model(outputs, &mut session, function.0)?;
        web_function(&mut session, outputs, function)?;
    }
    crate::gui::training_actions(outputs)?;
    crate::training::render(outputs)?;
    crate::preview::render(&mut session, outputs)
}

pub(crate) fn render(outputs: &Outputs) -> Result<()> {
    let mut session = source_models(outputs)?;
    let banks = if outputs.includes(Host::View) || cfg!(feature = "recordings") {
        crate::recordings::render(&mut session, outputs)?
    } else {
        String::new()
    };
    crate::display::render(&mut session, outputs)?;
    if outputs.includes(Host::View) {
        crate::raster_ops::turf_names(&mut session, outputs)?;
        crate::identification::render(outputs)?;
        instruments(&mut session, outputs)?;
        outputs.write(
            "crates/rumoca-lab/src/deck/generated/tower.json",
            crate::flight::tower(&mut session)?,
        )?;
        for (model, file) in VIEW {
            let (dir, stem) = file.split_once('/').context("missing evaluator module")?;
            let file = format!("crates/rumoca-lab/src/{dir}/generated/{stem}.rs");
            evaluator(&mut session, outputs, model, &file)?;
        }
    }
    if outputs.includes(Host::Bevy) {
        desktop_view(&mut session, outputs)?;
    }
    if outputs.includes(Host::Bevy) || outputs.includes(Host::WebGpu) {
        crate::identification::shader(outputs)?;
        renderer(&mut session, outputs)?;
    }
    if outputs.includes(Host::Web) {
        crate::training::render(outputs)?;
        for &function in WEB_FUNCTIONS {
            web_function(&mut session, outputs, function)?;
        }
        anyhow::ensure!(
            !banks.is_empty(),
            "Web projections require the recordings feature"
        );
        crate::flight::render(&mut session, outputs, &banks)?;
        crate::preview::render(&mut session, outputs)?;
        crate::ocean::wind_tunnel(&mut session, outputs)?;
        crate::ocean::render(outputs)?;
    }
    Ok(())
}

fn desktop_view(session: &mut Session, outputs: &Outputs) -> Result<()> {
    for (name, file) in [
        ("BeamSample", "beam_sample"),
        ("FlowProjection.FlowBounds", "flow_bounds"),
        ("FlowProjection.ImpactBounds", "impact_bounds"),
        ("PathView.Section", "camera_path_section"),
        ("PathView.Segment", "camera_path_segment"),
        ("PathView.Pin", "camera_path_pin"),
        ("PathView.Axes", "camera_path_axes"),
        ("SceneFrame.LinkAxis", "camera_link_axis"),
        ("CameraView.Eye", "camera_eye"),
        ("CameraView.Tracking", "camera_tracking"),
        ("CameraView.Preset", "camera_preset"),
        ("CameraView.Selection", "camera_selection"),
        ("CameraView.Motion", "camera_motion"),
        ("CameraView.Clearance", "camera_clearance"),
        ("CameraView.Gesture", "camera_gesture"),
        ("CameraView.Placement", "camera_placement"),
        ("CameraView.Framing", "camera_framing"),
        ("CameraView.Rotate", "camera_rotate"),
        ("CameraView.Zoom", "camera_zoom"),
        ("CameraView.Lens", "camera_lens"),
        ("CameraView.Aim", "camera_aim"),
        ("CameraView.Orbit", "camera_orbit"),
        ("CameraView.WorldZoom", "camera_world_zoom"),
        ("CameraView.WorldFocus", "camera_world_focus"),
        ("CameraView.WorldOrbit", "camera_world_orbit"),
        ("CameraView.WorldLens", "camera_world_lens"),
        ("CameraView.WorldFrame", "camera_world_frame"),
        ("CameraView.WorldEye", "camera_world_eye"),
        ("GeographicView.Site", "camera_geo_site"),
        ("GeographicView.Axis", "camera_geo_axis"),
        ("GeographicView.Ground", "camera_geo_ground"),
        ("WorldTiles.Profile", "camera_tile_profile"),
        ("WorldTiles.SunShadow", "camera_sun_shadow"),
        ("WorldTiles.Envelope", "camera_tile_envelope"),
        ("WorldTiles.Footprint", "camera_tile_footprint"),
        ("WorldTiles.Launch", "camera_tile_launch"),
        ("WorldTiles.Travel", "camera_tile_travel"),
        ("WorldTiles.FlightTravel", "camera_tile_flight_travel"),
        ("WorldTiles.FlightDetail", "camera_tile_flight_detail"),
        ("WorldTiles.Transition", "camera_tile_transition"),
        ("WorldTiles.Choice", "camera_tile_choice"),
        ("WorldTiles.Interior", "camera_tile_interior"),
        ("WorldTiles.Queue", "camera_tile_queue"),
        ("EarthAtmosphere.Shelter", "camera_precipitation_shelter"),
        ("StreetView.Admission", "camera_street_admission"),
        ("StreetView.Clock", "camera_street_clock"),
        ("StreetView.Progress", "camera_street_progress"),
        ("StreetView.Pose", "camera_street_pose"),
        ("StreetView.WalkerJoint", "camera_street_walker_joint"),
        ("StreetView.WalkerLook", "camera_street_walker_look"),
        ("StreetView.WalkerFabric", "camera_street_walker_fabric"),
        ("VehicleFleet.Actor", "camera_vehicle_actor"),
        ("WorldTiles.Spawn", "camera_tile_spawn"),
        ("WorldTiles.Surface", "camera_tile_surface"),
        ("EarthPlanet.ShellOffsets", "camera_shell_offsets"),
    ] {
        evaluator(
            session,
            outputs,
            &format!("Rumoca.Rendering.{name}"),
            &format!("crates/rumoca-lab-bevy/src/{file}.rs"),
        )?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn training_catalog_matches_browser_and_web_projections() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let catalog = temp.path().join("catalog");
        crate::generate(Host::TrainingCatalog, catalog.clone(), false, None)?;
        let web = Outputs {
            host: Host::Web,
            root: crate::workspace(),
            destination: temp.path().join("web"),
            tracked: None,
        };
        crate::gui::browser_controls(&web)?;
        crate::training::render(&web)?;
        for file in [
            "packages/model-browser/gui-browser.mjs",
            "packages/lab/viewer/gui-launcher.mjs",
            "packages/lab/viewer/generated/training-tasks.json",
        ] {
            ensure!(
                fs::read(catalog.join(file))? == fs::read(web.destination.join(file))?,
                "training catalog and web projections differ for {file}"
            );
        }
        ensure!(!catalog.join("packages/lab/viewer/carry").exists());
        Ok(())
    }

    #[test]
    fn training_viewer_matches_web_projections() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let training = temp.path().join("viewer");
        crate::generate(Host::Training, training.clone(), false, None)?;
        let web = Outputs {
            host: Host::Web,
            root: crate::workspace(),
            destination: temp.path().join("web"),
            tracked: None,
        };
        let mut session = source_models(&web)?;
        for &function in WEB_FUNCTIONS {
            web_function(&mut session, &web, function)?;
        }
        crate::gui::training_actions(&web)?;
        crate::training::render(&web)?;
        crate::preview::render(&mut session, &web)?;
        let viewer = web.destination.join("packages/lab/viewer");
        for file in [
            "level-of-detail.mjs",
            "agibot-visor.mjs",
            "carry/replay-audio.mjs",
            "gui-actions.mjs",
            "generated/training-tasks.json",
            "generated/moving-materials.mjs",
        ] {
            ensure!(
                fs::read(training.join(file))? == fs::read(viewer.join(file))?,
                "training and web projections differ for {file}"
            );
        }
        assert_eq!(fs::read_dir(&training)?.count(), 5);
        assert_eq!(fs::read_dir(training.join("generated"))?.count(), 2);
        Ok(())
    }
}
