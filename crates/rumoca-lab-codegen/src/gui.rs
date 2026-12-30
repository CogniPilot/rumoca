pub(crate) mod scenario;

use crate::{Host, Outputs, deck};
use anyhow::{Context, Result, ensure};
use rumoca_compile::{Session, codegen::render_flat_template_with_name};
use std::fs;
use std::path::Path;

const PACK: &str = "modelica/packs/RumPakStd";
const VIEWER: &str = "packages/lab/viewer";
const VIEW: &str = "crates/rumoca-lab/src";
const BEVY: &str = "crates/rumoca-lab-bevy/src";

struct Projection {
    model: String,
    template: &'static str,
    output: String,
}

fn shared() -> Vec<Projection> {
    [
        ("Default", "ocean.html", format!("{VIEWER}/index.html")),
        (
            "Default",
            "actions.rs",
            format!("{VIEW}/actions/generated.rs"),
        ),
        (
            "DisplayOptions",
            "dialog.rs",
            format!("{VIEW}/app/description/generated.rs"),
        ),
        (
            "ModelBrowser",
            "browser.mjs",
            String::from("packages/model-browser/gui-browser.mjs"),
        ),
        (
            "Launcher",
            "launcher.mjs",
            format!("{VIEWER}/gui-launcher.mjs"),
        ),
        (
            "Launcher",
            "launcher.rs",
            format!("{BEVY}/desktop/launch/menu/generated.rs"),
        ),
    ]
    .into_iter()
    .map(|(model, template, output)| Projection {
        model: format!("Rumoca.GUI.{model}"),
        template,
        output,
    })
    .chain([
        Projection {
            model: String::from("RumPakStd.GUI.SessionControls"),
            template: "actions.mjs",
            output: format!("{VIEWER}/gui-actions.mjs"),
        },
        Projection {
            model: String::from("RumPakStd.Entities.Defender110.Controls"),
            template: "drive.json",
            output: format!("{VIEWER}/generated/drive.json"),
        },
        Projection {
            model: String::from("RumPakStd.Worlds.CoastalDrive.Display"),
            template: "coastal.json",
            output: format!("{VIEWER}/generated/coastal.json"),
        },
        Projection {
            model: String::from("RumPakStd.Worlds.Ocean.Harbor.Stations"),
            template: "stations.json",
            output: format!("{VIEWER}/generated/stations.json"),
        },
        Projection {
            model: String::from("FleetCatalog"),
            template: "fleet.json",
            output: format!("{VIEWER}/generated/fleet.json"),
        },
        Projection {
            model: String::from("VehicleBeams"),
            template: "beams.json",
            output: format!("{VIEWER}/vehicle-beams.json"),
        },
        Projection {
            model: String::from("VehicleVolumes"),
            template: "volumes.json",
            output: format!("{VIEWER}/vehicle-volumes.json"),
        },
        Projection {
            model: String::from("WorldSites"),
            template: "earth.json",
            output: format!("{VIEWER}/earth-sites.json"),
        },
        Projection {
            model: String::from("WorldSites"),
            template: "lamps.rs",
            output: format!("{BEVY}/desktop/launch/ground_lights/generated.rs"),
        },
        Projection {
            model: String::from("WorldCharts"),
            template: "charts.mjs",
            output: format!("{VIEWER}/gui-charts.mjs"),
        },
        Projection {
            model: String::from("WorldCharts"),
            template: "charts.rs",
            output: format!("{VIEW}/chart/generated.rs"),
        },
    ])
    .collect()
}

fn load(session: &mut Session, path: &Path) -> Result<()> {
    let source = fs::read_to_string(path).with_context(|| path.display().to_string())?;
    session.add_document(&path.to_string_lossy(), &source)
}

fn surveys(root: &Path, session: &mut Session) -> Result<()> {
    let mut paths = Vec::new();
    for entry in fs::read_dir(root.join("modelica/packs"))? {
        let worlds = entry?.path().join("Worlds");
        if !worlds.is_dir() {
            continue;
        }
        for world in fs::read_dir(worlds)? {
            let layout = world?.path().join("Layout.mo");
            if layout.is_file() {
                paths.push(layout);
            }
        }
    }
    paths.sort();
    for path in paths {
        load(session, &path)?;
    }
    Ok(())
}

fn charts(root: &Path, session: &mut Session) -> Result<()> {
    load(
        session,
        &root.join(PACK).join("Worlds/CoastalDrive/Display.mo"),
    )?;
    load(session, &root.join("modelica/Rumoca/Rendering/Lens.mo"))?;
    load(session, &root.join("modelica/Rumoca/Rendering/Beam.mo"))?;
    pack_model(root, session, "VehicleBeams", "ExteriorLights", "")?;
    load(
        session,
        &root.join("modelica/Rumoca/Rendering/FlowVolume.mo"),
    )?;
    pack_model(root, session, "VehicleVolumes", "ExteriorVolumes", "")?;
    load(session, &root.join("modelica/Rumoca/GUI/FleetMember.mo"))?;
    pack_model(root, session, "FleetCatalog", "Fleet", "")?;
    load(
        session,
        &root.join(PACK).join("Worlds/Ocean/Harbor/Stations.mo"),
    )?;
    load(session, &root.join("modelica/Rumoca/Weather/package.mo"))?;
    pack_model(root, session, "WorldSites", "EarthSites", "")?;
    world_charts(root, session)
}

fn world_charts(root: &Path, session: &mut Session) -> Result<()> {
    surveys(root, session)?;
    load(session, &root.join("modelica/Rumoca/GUI/CruiserSonar.mo"))?;
    load(session, &root.join("modelica/Rumoca/GUI/Sailing.mo"))?;
    load(session, &root.join("modelica/Rumoca/GUI/Instruments.mo"))?;
    pack_model(
        root,
        session,
        "WorldCharts",
        "Charts",
        "  extends RumPakStd.GUI.Charts;\n  Rumoca.GUI.CruiserSonar.Panel sonar;\n  Rumoca.GUI.Sailing.Panel sailing;\n",
    )
}

fn pack_model(
    root: &Path,
    session: &mut Session,
    name: &str,
    class: &str,
    base: &str,
) -> Result<()> {
    let mut source = format!("model {name}\n{base}");
    for qualified in pack_classes(root, session, class)? {
        source.push_str(&format!("  extends {qualified};\n"));
    }
    source.push_str(&format!("end {name};"));
    session.add_document(&format!("{name}.mo"), &source)
}

pub(super) fn pack_classes(root: &Path, session: &mut Session, class: &str) -> Result<Vec<String>> {
    let mut classes = Vec::new();
    let packs = fs::read_dir(root.join("modelica/packs"))?;
    let mut paths = packs
        .map(|entry| entry.map(|e| e.path().join(format!("{class}.mo"))))
        .collect::<std::io::Result<Vec<_>>>()?;
    paths.sort();
    for path in paths.into_iter().filter(|p| p.is_file()) {
        let pack = path
            .parent()
            .and_then(Path::file_name)
            .and_then(|s| s.to_str())
            .context("Invalid pack name")?;
        load(session, &path)?;
        classes.push(format!("{pack}.{class}"));
    }
    Ok(classes)
}

fn panels(root: &Path, session: &mut Session, filter: Option<&str>) -> Result<Vec<Projection>> {
    let mut panels = Vec::new();
    for entry in fs::read_dir(root.join(PACK).join("Entities"))? {
        let path = entry?.path();
        let file = path.join("Controls.mo");
        if !file.is_file() {
            continue;
        }
        let entity = path
            .file_name()
            .and_then(|s| s.to_str())
            .context("Invalid entity directory")?;
        if filter.is_some_and(|name| !name.eq_ignore_ascii_case(entity)) {
            continue;
        }
        load(session, &file)?;
        panels.push(Projection {
            model: format!("RumPakStd.Entities.{entity}.Controls"),
            template: "controls.rs",
            output: format!("{VIEW}/generated/mod.rs"),
        });
    }
    ensure!(
        !panels.is_empty(),
        "No Controls.mo found for {}",
        filter.unwrap_or("any entity")
    );
    panels.sort_by_key(|p| p.model.to_ascii_lowercase());
    Ok(panels)
}

fn instrument_panels(
    root: &Path,
    session: &mut Session,
    controls: &[Projection],
) -> Result<Vec<Projection>> {
    let mut targets = Vec::new();
    for panel in controls {
        let name = panel.model.trim_end_matches(".Controls");
        let entity = rumoca_core::top_level_last_segment(name);
        let file = root
            .join(PACK)
            .join("Entities")
            .join(entity)
            .join("FlightDeck.mo");
        if file.is_file() {
            load(session, &file)?;
            let id = entity.to_ascii_lowercase();
            for (template, output) in [
                ("deck.rs", format!("{VIEW}/deck/generated/{id}.rs")),
                ("deck.mjs", format!("{VIEWER}/gui-{id}-deck.mjs")),
            ] {
                targets.push(Projection {
                    model: format!("{name}.FlightDeck"),
                    template,
                    output,
                });
            }
        }
    }
    Ok(targets)
}

// Native and web controls bind these models by the same declared port names.
pub(crate) const COMMANDS: &[&str] = &[
    "ModifierGain",
    "StickDemand",
    "SwitchStart",
    "ControlPress",
    "ControlGate",
    "CommandCheck",
    "CommandWarning",
];

pub(crate) const TIMING: &[&str] = &[
    "TimingWindow",
    "TimingCursor",
    "TimingWork",
    "TimingLedger",
    "TimingAdvance",
    "TimingChoice",
    "TimingSegment",
    "TimingPeak",
    "TimingRates",
    "TimingPanel",
];

pub(crate) const PLACEMENT: &[&str] = &[
    "TagRule",
    "VariantChoice",
    "LaunchChoice",
    "LaunchTarget",
    "CameraAccess",
    "CameraMenu",
];

pub(crate) const CHART: &[&str] = &[
    "MapScope",
    "MapBounds",
    "MapFrame",
    "MapScreen",
    "MapWorld",
    "MapZoom",
    "MapMotion",
    "MapGesture",
    "MapLine",
    "MapFootprint",
    "MapSize",
    "MapRunway",
    "MapClearance",
    "MapBox",
];

pub(crate) const INSPECTION: &[&str] = &[
    "InspectionBox",
    "InspectionRegion",
    "InspectionSphere",
    "InspectionArrow",
    "InspectionMarker",
    "InspectionHit",
    "InspectionCycle",
    "InspectionTag",
    "InspectionSpace",
    "InspectionLegend",
];

fn chart_tables(root: &Path, session: &mut Session, out: &mut String) -> Result<()> {
    load(
        session,
        &root.join(PACK).join("Entities/AgibotA3Ultra/ServoAudio.mo"),
    )?;
    load(
        session,
        &root
            .join(PACK)
            .join("Worlds/IihrWaveBasin/OnrTumblehome/Trial.mo"),
    )?;
    load(session, &root.join(PACK).join("Training.mo"))?;
    for (class, binding) in [
        ("RumPakStd.Training.Rollout", "rollout"),
        ("Rumoca.GUI.Sailing.FinishRoster", "finishRoster"),
        (
            "RumPakStd.Entities.AgibotA3Ultra.ServoAudio.Rig",
            "servoRig",
        ),
    ] {
        let table = crate::flight::recording_table(session, class)?;
        out.push_str(&format!("export const {binding}=Object.freeze({table});\n"));
    }
    Ok(())
}

fn training_controls() -> impl Iterator<Item = (&'static str, &'static str)> {
    [
        "TrainingAngle",
        "SailStart",
        "SailLaunch",
        "SailCourse",
        "SailObservation",
        "SailScore",
        "SailTrim",
        "DuckPace",
        "DuckTwist",
        "DuckStep",
        "DuckGoal",
        "DuckScore",
        "DroneObservation",
        "DroneScore",
        "AcroObservation",
        "AcroScore",
        "AcroCommand",
        "PiccardPose",
        "PiccardTracking",
        "PiccardPilot",
        "BasinTracking",
        "BasinPilot",
        "BoatTracking",
        "ShaftMotion",
        "GullTracking",
        "GullScore",
        "SwimObservation",
        "SwimScore",
        "MantaTracking",
        "FinCommand",
        "PiccardStart",
        "DroneStart",
        "AcroStart",
        "BasinStart",
        "BoatStart",
        "SharkStart",
        "GullStart",
        "MantaStart",
    ]
    .into_iter()
    .map(|name| ("RumPakStd.Training", name))
}

fn trial_observations() -> impl Iterator<Item = (&'static str, &'static str)> {
    [
        "BasinMotion",
        "BasinRelease",
        "BasinSettings",
        "TurnGuide",
        "TurnCrossing",
        "BasinDrive",
        "BasinAdvance",
        "PlungerProgram",
        "TrainReadout",
        "TrialFrame",
        "ReplayGap",
        "GaugeScale",
        "GaugePoint",
        "BowGauge",
        "WaveCut",
        "TrialShaft",
        "TrialBlend",
        "TrialValue",
        "BladePose",
        "BladePanel",
        "BladeSide",
        "BladeSplit",
        "GaugeError",
        "WakeClock",
    ]
    .into_iter()
    .map(|name| ("RumPakStd.Worlds.IihrWaveBasin.OnrTumblehome.Trial", name))
}

fn chart_controls(root: &Path, session: &mut Session, out: &mut String) -> Result<()> {
    load(session, &root.join("modelica/Rumoca/GUI/Chart.mo"))?;
    load(session, &root.join("modelica/Rumoca/GUI/Inspection.mo"))?;
    // Browser interactions and canvas-only styling supplement the common geometry.
    let chart = CHART
        .iter()
        .copied()
        .chain([
            "MapPinch",
            "MapRunwayStrip",
            "MapRunwayName",
            "MapThreshold",
            "OverlayDensity",
        ])
        .map(|name| ("Rumoca.GUI.Chart", name));
    let inspection = INSPECTION
        .iter()
        .copied()
        .chain([
            "InspectionPoint",
            "InspectionPath",
            "InspectionStrip",
            "InspectionTip",
            "InspectionWake",
        ])
        .map(|name| ("Rumoca.GUI.Inspection", name));
    chart_tables(root, session, out)?;
    let servo = ["ServoTick", "ServoJoint", "ServoVoice"]
        .into_iter()
        .map(|name| ("RumPakStd.Entities.AgibotA3Ultra.ServoAudio", name));
    let sailing = [
        "RaceObservation",
        "FeedingObservation",
        "FinishTime",
        "LapTime",
        "SeaScale",
        "SeaCode",
        "SeaSample",
        "SeaHeight",
        "RaceClock",
        "RaceStart",
        "CourseTrack",
        "DialWind",
        "DialCourse",
        "DialFace",
        "DialMark",
        "DialRows",
    ]
    .into_iter()
    .map(|name| ("Rumoca.GUI.Sailing", name));
    let sonar = [
        "SonarSetup",
        "SonarReturn",
        "SonarSelect",
        "SonarEdge",
        "SonarNeighbors",
        "SonarCluster",
        "SonarAlarm",
        "SonarScreen",
        "SonarRing",
        "SonarFace",
        "SonarHit",
        "SonarChart",
        "SonarFix",
        "SonarCrossing",
        "SonarContour",
        "SonarBand",
        "SonarWreck",
    ]
    .into_iter()
    .map(|name| ("Rumoca.GUI.CruiserSonar", name));
    load(session, &root.join("modelica/Rumoca/Geodesy/LocalMap.mo"))?;
    let maps = [
        "GeoLabel",
        "GeoPoint",
        "GeoOffset",
        "TileZoom",
        "TileIndex",
        "TileWindow",
        "TileCell",
    ]
    .into_iter()
    .map(|name| ("Rumoca.Geodesy.LocalMap", name));
    control_functions(
        root,
        session,
        out,
        chart
            .chain(inspection)
            .chain(servo)
            .chain(trial_observations())
            .chain(training_controls())
            .chain(sailing)
            .chain(sonar)
            .chain(maps),
    )
}

pub(crate) fn control_functions<'a>(
    root: &Path,
    session: &mut Session,
    out: &mut String,
    models: impl Iterator<Item = (&'a str, &'a str)>,
) -> Result<()> {
    let target = root.join(crate::models::MATERIAL_PLAN);
    let target = target.to_str().context("non-Unicode GUI target")?;
    crate::materials::browser_intrinsics(out);
    for (package, name) in models {
        let model = format!("{package}.{name}");
        let (plan, inputs, fields) = crate::models::material(session, &model, target)?;
        crate::flight::function(out, &plan, name, &inputs, &fields)?;
    }
    Ok(())
}

fn flight_controls(
    root: &Path,
    session: &mut Session,
    panel: &Projection,
    out: &mut String,
) -> Result<()> {
    let name = format!("{}.Controls", panel.model.trim_end_matches(".FlightDeck"));
    let flat = session
        .compile_model_flat_strict_reachable_uncached_with_recovery(&name)
        .map_err(anyhow::Error::msg)?;
    let template = fs::read_to_string(root.join("packages/lab/gui-drive.json.jinja"))?;
    let data = render_flat_template_with_name(&flat, &template, &name)?;
    let panel: serde_json::Value = serde_json::from_str(&data)?;
    let mut inputs = serde_json::Map::new();
    for control in panel["controls"].as_array().context("Expected controls")? {
        let key = control["name"].as_str().context("Expected control name")?;
        inputs.insert(key.to_owned(), control.clone());
    }
    out.push_str(&format!(
        "\nexport const pilotInputs = Object.freeze({});\n",
        serde_json::Value::Object(inputs)
    ));
    out.push_str(&format!(
        "export const pilotReadouts = Object.freeze({});\n",
        panel["readouts"]
    ));
    out.push_str(&format!(
        "export const pilotLimits = Object.freeze({});\n",
        panel["limits"]
    ));
    load(session, &root.join("modelica/Rumoca/GUI/Instruments.mo"))?;
    let models = [
        "ChartBearing",
        "PanelAddress",
        "PanelGesture",
        "KeyTravel",
        "FlightPad",
        "FlightTrim",
        "FlightAxis",
        "FlightPower",
        "FlightReadout",
        "FlightSurface",
    ]
    .into_iter()
    .map(|name| ("Rumoca.GUI.Instruments", name));
    control_functions(root, session, out, models)
}

fn launcher_controls(root: &Path, session: &mut Session, source: &mut String) -> Result<()> {
    load(session, &root.join("modelica/Rumoca/GUI/Playback.mo"))?;
    load(session, &root.join("modelica/Rumoca/GUI/Placement.mo"))?;
    let mut links = crate::flight::recording_table(session, "RumPakStd.GUI.CatalogLinks")?;
    links["scenario"] = scenario::web();
    source.push_str(&format!(
        "export const catalogLinks=Object.freeze({links});\n"
    ));
    let placement = PLACEMENT
        .iter()
        .copied()
        .chain([
            "LaunchForm",
            "HostAccess",
            "HostSupply",
            "HostChoice",
            "CatalogLink",
            "Bookmark",
            "ServiceStatus",
            "SessionOffer",
            "ScenarioExport",
            "SpawnSlot",
            "SceneServices",
        ])
        .map(|name| ("Rumoca.GUI.Placement", name));
    let models = [
        "SessionTransport",
        "SessionBuild",
        "SessionFrame",
        "PlayerSample",
        "PilotSample",
        "PilotLink",
        "PilotLaunch",
        "PilotAccess",
        "PolicyRecord",
        "PolicyCandidate",
        "PolicyOwner",
        "PolicyDemand",
    ]
    .into_iter()
    .map(|name| ("Rumoca.GUI.Playback", name))
    .chain(placement);
    control_functions(root, session, source, models)
}

const OCEAN_CONTROLS: &[&str] = &[
    "ShaftLever",
    "BoatHelm",
    "BoatReadout",
    "OceanWindow",
    "OceanFrame",
    "WalkingPoll",
    "PilotMotion",
];

fn render(root: &Path, session: &mut Session, panel: &Projection) -> Result<String> {
    let path = root.join(format!("packages/lab/gui-{}.jinja", panel.template));
    let template = fs::read_to_string(&path).with_context(|| path.display().to_string())?;
    let flat = session
        .compile_model_flat_strict_reachable_uncached_with_recovery(&panel.model)
        .map_err(anyhow::Error::msg)?;
    if panel.template.starts_with("deck.") {
        deck::validate(&flat).with_context(|| format!("Invalid panel {}", panel.model))?;
    }
    let mut source = render_flat_template_with_name(&flat, &template, &panel.model)?;
    if panel.template == "charts.mjs" {
        chart_controls(root, session, &mut source)?;
    } else if panel.template == "deck.mjs" {
        flight_controls(root, session, panel, &mut source)?;
    } else if panel.template == "launcher.mjs" {
        launcher_controls(root, session, &mut source)?;
    } else if panel.template == "actions.mjs" {
        let legend = crate::flight::recording_table(session, "RumPakStd.GUI.OceanLegend")?;
        source.push_str(&format!(
            "export const oceanLegend=Object.freeze({legend});\n"
        ));
        load(session, &root.join("modelica/Rumoca/GUI/Session.mo"))?;
        load(
            session,
            &root.join("modelica/Rumoca/Weather/Illumination.mo"),
        )?;
        load(session, &root.join("modelica/Rumoca/Weather/Timeline.mo"))?;
        load(session, &root.join("modelica/Rumoca/GUI/Performance.mo"))?;
        let controls = [
            "LoadProgress",
            "FormValue",
            "WindSetting",
            "OverrideTime",
            "DrawerInset",
            "ControlFace",
            "EffectsLevel",
            "SceneSurface",
            "AxisCommand",
            "ReadoutScale",
            "KeyResponse",
            "ChoiceChange",
            "DrawerTransition",
            "SwitchDisplay",
            "ChoiceAccess",
            "ChoiceAdvance",
            "TransmitterStick",
            "Relaunch",
            "WaveScope",
            "InspectionMode",
            "ForecastMode",
            "DrawingScale",
            "RayBuffer",
            "CloudTravel",
            "SkyStyle",
        ];
        let models = controls
            .into_iter()
            .chain(COMMANDS.iter().copied())
            .map(|name| ("Rumoca.GUI.Session", name))
            .chain(OCEAN_CONTROLS.iter().map(|&name| ("RumPakStd.GUI", name)))
            .chain([
                ("Rumoca.Weather", "Illumination"),
                ("Rumoca.Weather.Timeline", "WindSample"),
                ("Rumoca.Weather.Timeline", "SurfaceStore"),
                ("Rumoca.Weather.Timeline", "Season"),
                ("Rumoca.Weather.Timeline", "ForecastSource"),
                ("Rumoca.Weather.Timeline", "ForecastClock"),
                ("Rumoca.Weather.Timeline", "ForecastFields"),
                ("Rumoca.Weather.Timeline", "ForecastFrame"),
                ("Rumoca.Weather.Timeline", "ForecastEdit"),
                ("Rumoca.Weather.Timeline", "HourlyForecast"),
            ])
            .chain([
                ("Rumoca.Audio", "LandscapeCell"),
                ("Rumoca.Audio", "LandscapeMix"),
                ("Rumoca.Audio", "CueGate"),
                ("Rumoca.Audio", "CueCurve"),
                ("Rumoca.Audio", "CueTransition"),
                ("Rumoca.Audio", "ListenerProjection"),
                ("Rumoca.Audio", "CueMix"),
                ("Rumoca.Audio", "CueEnvelope"),
            ])
            .chain(
                TIMING
                    .iter()
                    .copied()
                    .chain([
                        "TimingPhases",
                        "TimingCost",
                        "TimingStatus",
                        "TimingCadence",
                        "TimingRefresh",
                        "TimingJob",
                        "TimingBatch",
                        "TimingScene",
                        "TimingScale",
                    ])
                    .map(|name| ("Rumoca.GUI.Performance", name)),
            );
        control_functions(root, session, &mut source, models)?;
    }
    Ok(source)
}

fn registry(root: &Path, session: &mut Session, panels: &[Projection]) -> Result<String> {
    let source = fs::read_to_string(root.join("packages/lab/gui-panels.rs.jinja"))?;
    let ids: Vec<_> = panels
        .iter()
        .map(|p| {
            p.model
                .strip_prefix("RumPakStd.Entities.")
                .and_then(|s| s.strip_suffix(".Controls"))
                .context("Expected entity controls")
        })
        .collect::<Result<_>>()?;
    let bindings = panels
        .iter()
        .map(|panel| render(root, session, panel).with_context(|| panel.model.clone()))
        .collect::<Result<Vec<_>>>()?;
    let rendered =
        minijinja::Environment::new().render_str(&source, minijinja::context!(ids, bindings))?;
    Ok(rendered)
}

fn gui_session(root: &Path) -> Result<Session> {
    let mut session = Session::default();
    load(&mut session, &root.join("modelica/Rumoca/Audio/package.mo"))?;
    load(&mut session, &root.join("modelica/Rumoca/GUI/package.mo"))?;
    load(&mut session, &root.join("modelica/Rumoca/GUI/Flight.mo"))?;
    load(&mut session, &root.join(PACK).join("GUI.mo"))?;
    Ok(session)
}

pub(crate) fn world_resource_ids(class: &str) -> Result<(&str, &str)> {
    let (pack, path) = rumoca_core::split_first_top_level(class)
        .with_context(|| format!("Missing pack in {class}"))?;
    let (world, _) = path
        .strip_prefix("Worlds.")
        .and_then(rumoca_core::split_first_top_level)
        .with_context(|| format!("Expected a qualified pack world, got {class}"))?;
    ensure!(
        rumoca_core::is_plain_identifier(pack) && rumoca_core::is_plain_identifier(world),
        "Invalid world path {class}"
    );
    Ok((pack, world))
}

#[cfg(feature = "charts")]
pub(crate) fn chart_layers(root: &Path) -> Result<rumoca_ir_flat::Model> {
    let mut session = gui_session(root)?;
    world_charts(root, &mut session)?;
    session
        .compile_model_flat_strict_reachable_uncached_with_recovery("WorldCharts")
        .map_err(anyhow::Error::msg)
}

pub(crate) fn browser_controls(outputs: &Outputs) -> Result<()> {
    let root = outputs.root.as_path();
    let mut session = gui_session(root)?;
    for panel in shared()
        .into_iter()
        .filter(|p| matches!(p.template, "browser.mjs" | "launcher.mjs"))
    {
        outputs.write(&panel.output, render(root, &mut session, &panel)?)?;
    }
    Ok(())
}

pub(crate) fn training_actions(outputs: &Outputs) -> Result<()> {
    let root = outputs.root.as_path();
    let mut session = gui_session(root)?;
    load(
        &mut session,
        &root.join("modelica/Rumoca/Weather/package.mo"),
    )?;
    let panel = shared()
        .into_iter()
        .find(|p| p.template == "actions.mjs")
        .context("missing session controls")?;
    outputs.write(&panel.output, render(root, &mut session, &panel)?)
}

pub(crate) fn render_panels(outputs: &Outputs, filter: Option<&str>) -> Result<()> {
    let root = outputs.root.as_path();
    let mut session = gui_session(root)?;
    let panels = panels(root, &mut session, filter)?;
    if outputs.includes(Host::View) || filter.is_some() {
        let source = registry(root, &mut session, &panels)?;
        if filter.is_none() {
            outputs.write(&format!("{VIEW}/generated/mod.rs"), source)?;
        }
    }
    let mut targets = instrument_panels(root, &mut session, &panels)?;
    if filter.is_none() {
        charts(root, &mut session)?;
        targets.extend(shared());
    }
    for target in targets {
        let host = if target.output.starts_with(VIEW) {
            Host::View
        } else if target.output.starts_with(BEVY) {
            Host::Bevy
        } else {
            Host::Web
        };
        let shared_json = matches!(
            target.template,
            "beams.json" | "volumes.json" | "earth.json" | "drive.json"
        );
        let required = outputs.includes(host) || (shared_json && outputs.includes(Host::Bevy));
        if required || filter.is_some() {
            let rendered = render(root, &mut session, &target).with_context(|| target.model)?;
            if target.template == "earth.json" {
                crate::ground_lights::generate(outputs, &mut session, &rendered)?;
            }
            if required {
                outputs.write(&target.output, rendered)?;
            }
        }
    }
    Ok(())
}
