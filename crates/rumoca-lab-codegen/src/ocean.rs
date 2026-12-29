//! Sample the same Modelica surfaces used for Ocean contact and rendering.
use crate::Outputs;
use anyhow::{Context, Result, ensure};
use rumoca_compile::Session;
use rumoca_sim::{SimOptions, SimulationSession};
use serde_json::json;
use std::fs;

const PACK: &str = "modelica/packs/RumPakStd/Worlds/Ocean";
const WEB: &str = "packages/lab/viewer/generated";

fn sample_model(outputs: &Outputs, name: &str, sources: &[&str]) -> Result<SimulationSession> {
    let mut compiler = Session::default();
    for file in sources {
        let path = outputs.root.join(file);
        compiler.add_document(&path.to_string_lossy(), &fs::read_to_string(&path)?)?;
    }
    let (result, _) = compiler
        .compile_model_strict_once(name)
        .map_err(|report| anyhow::anyhow!("{name}: {}", report.failure_summary(6)))?
        .into_parts();
    Ok(SimulationSession::new(&result.dae, SimOptions::default())?)
}

fn value(session: &SimulationSession, name: &str) -> Result<f64> {
    session
        .get(name)?
        .filter(|x| x.is_finite())
        .with_context(|| format!("Missing or invalid Ocean output {name}"))
}

fn count(number: f64) -> Result<usize> {
    ensure!(
        number > 0. && number.fract() == 0.,
        "Invalid Ocean grid dimension {number}"
    );
    Ok(number as usize)
}

fn bed(outputs: &Outputs) -> Result<serde_json::Value> {
    let mut survey = sample_model(
        outputs,
        "Rumoca.Marine.Harbor.BedGrid.Sample",
        &["modelica/Rumoca/Marine/Harbor/BedGrid.mo"],
    )?;
    let cells = count(value(&survey, "cellCount")?)?;
    let mut samples = Vec::new();
    for east in 0..=cells {
        for north in 0..=cells {
            survey.set_inputs(&[("eastIndex", east as f64), ("northIndex", north as f64)])?;
            survey.step(0.001)?;
            samples.push(value(&survey, "elevation")?);
        }
    }
    let field = |name: &str| value(&survey, name);
    Ok(json!({
        "min": field("minimum")?, "max": field("maximum")?, "step": field("stepSize")?,
        "datum": field("base")?, "cells": cells, "samples": samples,
        "abyss": { "east": field("eastCenter")?, "north": field("northCenter")?,
            "eastRadius": field("eastRadius")?, "northRadius": field("northRadius")? }
    }))
}

fn starts(outputs: &Outputs) -> Result<serde_json::Value> {
    let survey = sample_model(
        outputs,
        "RumPakStd.Worlds.Ocean.Harbor.StartSites.Survey",
        &[
            "modelica/Rumoca/Collision/package.mo",
            "modelica/Rumoca/Marine/Sailing/Shore.mo",
            "modelica/Rumoca/Marine/Harbor/BedGrid.mo",
            "modelica/Rumoca/Marine/Harbor/Bathymetry.mo",
            &format!("{PACK}/Harbor/StartSites.mo"),
        ],
    )?;
    let mut starts = json!({});
    let wreck =
        "east north halfLength halfBeam height burial approachEast approachNorth approachUp";
    for (site, fields) in [
        ("committee", "x y"),
        ("island", "x y"),
        ("walk", "x y"),
        ("ramp", "x y"),
        ("pad", "width length"),
        ("roof", "width length thickness"),
        ("launchPad", "aft top"),
        ("jetty", "x y yaw"),
        ("beach", "x y"),
        ("diverStart", "x y z yaw"),
        ("diverReef", "x y z yaw"),
        ("subReef", "x y z yaw"),
        ("abyss", "x y z yaw"),
        ("yatush", wreck),
        ("satil", &format!("{wreck} approachTargetEast")),
        ("wind", "windBearing windSpeed"),
        ("gate", "gateEast gateNorth lineLength"),
    ] {
        for (i, field) in fields.split_whitespace().enumerate() {
            starts[site][field] = json!(value(&survey, &format!("{site}[{}]", i + 1))?);
        }
    }
    let catalog: serde_json::Value = serde_json::from_str(&fs::read_to_string(
        outputs.root.join(PACK).join("model.json"),
    )?)?;
    let points = catalog["spawnPoints"]
        .as_array()
        .context("missing Ocean spawn points")?;
    for id in ["launch", "offshore"] {
        let point = points
            .iter()
            .find(|p| p["id"] == id)
            .with_context(|| format!("missing Ocean start {id}"))?;
        let [x, y, _]: [f64; 3] = serde_json::from_value(point["positionENU"].clone())?;
        starts[id] = json!({"x": x, "y": y});
    }
    Ok(starts)
}

fn island(outputs: &Outputs) -> Result<()> {
    let mut surface = sample_model(
        outputs,
        "RumPakStd.Worlds.Ocean.IslandSurface",
        &[
            "modelica/Rumoca/Collision/package.mo",
            "modelica/Rumoca/Marine/Sailing/Shore.mo",
            &format!("{PACK}/IslandSurface.mo"),
        ],
    )?;
    let field = |name: &str| value(&surface, name);
    let center = [field("centerEast")?, field("centerNorth")?];
    let (width, height) = (field("width")?, field("height")?);
    let (dx, dy) = (field("stepEast")?, field("stepNorth")?);
    let (columns, rows) = (count(width / dx)?, count(height / dy)?);
    let mut boulders = Vec::new();
    for i in 1..=count(field("boulderCount")?)? {
        let mut rock = [0.; 13];
        for (j, cell) in rock.iter_mut().enumerate() {
            *cell = field(&format!("boulders[{i},{}]", j + 1))?;
        }
        boulders.push(rock);
    }
    let mut samples = Vec::new();
    for row in 0..=rows {
        let north = row as f64 * dy - height / 2.;
        for column in 0..=columns {
            let east = column as f64 * dx - width / 2.;
            surface.set_inputs(&[("east", east), ("north", north)])?;
            surface.step(0.001)?;
            samples.push((value(&surface, "elevation")? * 1e9).round() / 1e9);
        }
    }
    let data = json!({ "center":center, "width":width, "height":height, "columns":columns,
        "rows":rows, "samples":samples, "boulders":boulders, "bed":bed(outputs)?, "starts":starts(outputs)? });
    outputs.write(&format!("{WEB}/island.json"), serde_json::to_vec(&data)?)
}

fn breaker(outputs: &Outputs) -> Result<()> {
    let mut strip = sample_model(
        outputs,
        "RumPakStd.Worlds.Ocean.ShoreBreaker",
        &[&format!("{PACK}/ShoreBreaker.mo")],
    )?;
    let phases = count(value(&strip, "phaseCount")?)?;
    let points = count(value(&strip, "stationCount")?)?;
    let samples = count(value(&strip, "sampleCount")?)?;
    ensure!(
        phases > 1 && points > 1 && samples >= points,
        "Invalid breaker strip"
    );
    let mut controls = Vec::with_capacity(phases);
    let mut data = Vec::with_capacity(phases * samples * 4);
    for frame in 0..phases {
        strip.set_input("phase", frame as f64 / (phases - 1) as f64)?;
        strip.step(0.001)?;
        let mut section = Vec::new();
        for i in 1..=points {
            let sample = |name: &str| value(&strip, &format!("{name}[{i}]"));
            section.push([sample("inland")?, sample("height")?]);
        }
        controls.push(section);
        for i in 1..=samples {
            for channel in 1..=4 {
                data.push(value(&strip, &format!("strip[{i},{channel}]"))?);
            }
        }
    }
    let motion = json!({
        "stations": points - 1, "dimensions": [samples, phases],
        "controls": controls, "data": data,
    });
    outputs.write(
        &format!("{WEB}/shore-motion.json"),
        serde_json::to_vec(&motion)?,
    )
}

const HARBOR_CONTROLS: &[(&str, &[&str])] = &[
    (
        "Rumoca.Marine.Sailing.RaceControl",
        &[
            "RaceStart",
            "RaceObserver",
            "RacePeer",
            "RaceMarkForce",
            "RaceHeat",
            "RaceTack",
            "RaceClaim",
            "RaceCall",
            "RaceContact",
            "RaceMark",
            "RacePenalty",
            "RaceTurn",
            "RaceProgress",
            "RaceGate",
            "RaceLeg",
            "RacerLaunch",
            "RacerValue",
            "RacerBlend",
            "RacerPose",
        ],
    ),
    (
        "RumPakStd.Worlds.Ocean.Harbor.Patrol",
        &["FleetStart", "PatrolOrbit"],
    ),
    (
        "RumPakStd.Worlds.Ocean.Harbor.BoardwalkPatrol",
        &[
            "WalkEdge",
            "WalkOffset",
            "WalkPoint",
            "WalkNearest",
            "WalkSchedule",
            "WalkChorus",
            "WalkApproach",
            "WalkLook",
            "WalkFollow",
            "WalkDrive",
        ],
    ),
    (
        "RumPakStd.Worlds.Ocean.Harbor.AirTaxi",
        &[
            "TaxiBid",
            "TaxiStart",
            "TaxiClock",
            "TaxiStep",
            "TaxiSequence",
            "TaxiPickup",
            "TaxiLine",
            "TaxiGrip",
            "TaxiOffer",
            "TaxiMission",
            "TaxiMotion",
            "TaxiAttitude",
            "TaxiTip",
            "TaxiCableAxis",
        ],
    ),
];

pub(crate) fn race_controls(session: &mut Session, path: &str, source: &mut String) -> Result<()> {
    use std::fmt::Write;
    let table =
        crate::flight::recording_table(session, "RumPakStd.Worlds.Ocean.Harbor.RaceCourses")?;
    writeln!(source, "export const raceCourses = Object.freeze({table});")?;
    let routes =
        crate::flight::recording_table(session, "RumPakStd.Worlds.Ocean.Harbor.Patrol.Routes")?;
    writeln!(
        source,
        "export const patrolRoutes = Object.freeze({routes});"
    )?;
    for (namespace, members) in HARBOR_CONTROLS {
        for name in *members {
            let class = format!("{namespace}.{name}");
            let (plan, inputs, fields) = crate::models::material(session, &class, path)?;
            crate::flight::function(source, &plan, name, &inputs, &fields)?;
        }
    }
    Ok(())
}

pub(super) fn wind_tunnel(session: &mut Session, outputs: &Outputs) -> Result<()> {
    use std::fmt::Write;
    const CLASS: &str = "Rumoca.Marine.Sailing.WindTunnel";
    let root = &outputs.root;
    crate::models::load(
        session,
        &root.join("modelica/Rumoca/Marine/Sailing/WindTunnel.mo"),
    )?;
    let target = root.join(crate::models::MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode material plan")?;
    let mut source =
        String::from("// Generated from Rumoca.Marine.Sailing.WindTunnel by Rumoca.\n");
    crate::materials::browser_intrinsics(&mut source);
    for table in [
        "Section",
        "Parts",
        "Layout",
        "Workshop",
        "Structure",
        "Equipment",
        "Finishes",
        "Taps",
    ] {
        let data = crate::flight::recording_table(session, &format!("{CLASS}.{table}"))?;
        writeln!(source, "export const {table} = Object.freeze({data});")?;
    }
    for name in [
        "Frame",
        "Support",
        "Vane",
        "Ring",
        "Blade",
        "Guard",
        "Cell",
        "Screen",
        "Platform",
        "Plate",
        "Fixture",
        "PaperPoint",
        "Sail",
        "PressureRun",
        "PressureLine",
    ] {
        let class = format!("{CLASS}.{name}");
        let (plan, inputs, fields) = crate::models::material(session, &class, path)?;
        crate::flight::function(&mut source, &plan, name, &inputs, &fields)?;
    }
    outputs.write(&format!("{WEB}/yru-geometry.mjs"), source)
}

pub(super) fn render(outputs: &Outputs) -> Result<()> {
    island(outputs)?;
    breaker(outputs)
}
