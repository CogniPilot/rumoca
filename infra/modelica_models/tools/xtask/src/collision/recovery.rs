use std::collections::BTreeMap;
use std::env;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::Instant;

use anyhow::{Context, Result, ensure};
use clap::{Args, ValueEnum};
use serde::Serialize;

use super::build::{self, Tools};
use super::distance::norm;
use super::{RUN_TIMEOUT, directory, median, sha256, write_json};
use crate::process;

const DT: f64 = 0.001;
const STEPS: usize = 2000;
const RADIUS: f64 = 0.25;
const DISTANCE: f64 = 0.30;
const MASS: f64 = 1.0;
const THRESHOLD: f64 = -0.001;

#[derive(Args)]
pub struct Options {
    #[arg(long, default_value = "target/collision-recovery")]
    output: PathBuf,
    #[arg(long, default_values = ["openmodelica", "mujoco", "bullet", "rapier"])]
    engine: Vec<Engine>,
    #[arg(long, default_value_t = 3, value_parser = clap::value_parser!(u32).range(1..))]
    repeats: u32,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, ValueEnum)]
enum Engine {
    Openmodelica,
    Mujoco,
    Bullet,
    Rapier,
}

#[derive(Clone, Copy)]
struct State {
    positions: [[f64; 3]; 2],
    velocities: [[f64; 3]; 2],
}

struct Row {
    time: f64,
    gap: f64,
    speed: f64,
    displacement_speed: f64,
    momentum_drift: f64,
}

#[derive(Serialize)]
struct ResultRow {
    implementation: String,
    initial_gap_m: f64,
    gap_m_by_time_s: BTreeMap<String, f64>,
    first_sample_with_gap_at_least_minus_1mm_s: Option<f64>,
    peak_sampled_speed_m_s: f64,
    peak_displacement_speed_m_s: f64,
    integral_of_peak_body_speed_m: f64,
    max_momentum_drift_kg_m_s: f64,
    process_wall_ms: Timings,
}

#[derive(Serialize)]
struct Timings {
    median: f64,
    samples: Vec<f64>,
}

pub fn run(tools: &Tools<'_>, options: Options) -> Result<()> {
    let output = directory(&options.output)?;
    let mut reports = BTreeMap::new();
    let mut seen = Vec::new();
    for engine in options.engine {
        ensure!(!seen.contains(&engine), "duplicate engine {engine:?}");
        seen.push(engine);
        eprintln!("Building {engine:?}");
        run_engine(tools, &output, options.repeats, engine, &mut reports)
            .with_context(|| format!("run {engine:?} overlap recovery"))?;
    }
    let mut sources = BTreeMap::new();
    for file in [
        "Collision/package.mo",
        "MultiBodyLie/Collision.mo",
        "MultiBodyLie/package.mo",
        "tools/collision_bench/recovery/OverlapRecovery.mo.in",
        "tools/collision_bench/recovery/mujoco.c",
        "tools/collision_bench/recovery/bullet.cpp",
        "tools/collision_bench/recovery/rapier/src/main.rs",
        "tools/collision_bench/recovery/rapier/Cargo.toml",
        "tools/xtask/src/collision/recovery.rs",
        "Cargo.lock",
    ] {
        sources.insert(file, sha256(&fs::read(tools.root.join(file))?));
    }
    let report = serde_json::json!({
        "fixture": {
            "radius_m": RADIUS, "initial_center_distance_m": DISTANCE, "each_mass_kg": MASS,
            "sample_dt_s": DT, "steps": STEPS, "threshold_gap_m": THRESHOLD
        },
        "sources_sha256": sources,
        "runs": reports,
    });
    write_json(&output.join("summary.json"), &report)
}

fn run_engine(
    tools: &Tools<'_>,
    output: &Path,
    repeats: u32,
    engine: Engine,
    reports: &mut BTreeMap<&'static str, ResultRow>,
) -> Result<()> {
    let work = tempfile::tempdir()?;
    let work = work.path();
    let adapter = work.join("adapter");
    let args = [
        DT.to_string(),
        STEPS.to_string(),
        RADIUS.to_string(),
        DISTANCE.to_string(),
        MASS.to_string(),
    ];
    match engine {
        Engine::Openmodelica => {
            let (mut command, description) = modelica(tools, work)?;
            command.arg(format!(
                "-r={}",
                output.join("modelica-state.csv").display()
            ));
            reports.insert(
                "modelica",
                record(&mut command, output, repeats, "modelica", Some(description))?,
            );
        }
        Engine::Mujoco => {
            tools.mujoco("recovery/mujoco.c", &adapter)?;
            let xml = work.join("overlap.xml");
            fs::write(&xml, mujoco_xml())?;
            reports.insert(
                "mujoco",
                record(
                    Command::new(adapter).arg(xml).arg(STEPS.to_string()),
                    output,
                    repeats,
                    "mujoco",
                    None,
                )?,
            );
        }
        Engine::Bullet => {
            tools.bullet("recovery/bullet.cpp", &adapter)?;
            for (name, split) in [("bullet-split", "1"), ("bullet-velocity", "0")] {
                reports.insert(
                    name,
                    record(
                        Command::new(&adapter).args(&args).arg(split),
                        output,
                        repeats,
                        name,
                        None,
                    )?,
                );
            }
        }
        Engine::Rapier => {
            tools.rust("rapier-overlap-recovery", &adapter)?;
            reports.insert(
                "rapier",
                record(
                    Command::new(adapter).args(args),
                    output,
                    repeats,
                    "rapier",
                    None,
                )?,
            );
        }
    }
    Ok(())
}

fn modelica(tools: &Tools<'_>, work: &Path) -> Result<(Command, String)> {
    let model = work.join("OverlapRecovery.mo");
    fs::copy(tools.source.join("recovery/OverlapRecovery.mo.in"), &model)?;
    let mut paths = vec![tools.root.to_path_buf()];
    let mut setup = "loadModel(Modelica, {\"4.1.0\"});".to_string();
    if let Some(msl) = tools.msl()? {
        let package = ["Modelica 4.1.0", "Modelica"]
            .into_iter()
            .map(|directory| msl.join(directory).join("package.mo"))
            .find(|path| path.is_file())
            .context("MSL directory lacks Modelica/package.mo")?;
        setup = format!("loadFile({});", serde_json::to_string(&package)?);
        paths.push(msl);
    }
    if let Some(existing) = env::var_os("OPENMODELICALIBRARY") {
        paths.extend(env::split_paths(&existing));
    }
    fs::write(
        work.join("build.mos"),
        format!(
            "setCommandLineOptions(\"--std=3.6 -n=2\");\n{setup} getErrorString();\n\
         loadModel(Collision); getErrorString();\nloadModel(MultiBodyLie); getErrorString();\n\
         loadFile(\"OverlapRecovery.mo\"); getErrorString();\n\
         buildModel(OverlapRecovery, stopTime={}, numberOfIntervals={STEPS}, method=\"dassl\", tolerance=1e-9,\n\
         outputFormat=\"csv\", variableFilter=\"time|xA.*|xB.*|vA.*|vB.*\"); getErrorString();\n",
            DT * STEPS as f64
        ),
    )?;
    let built = build::run(
        tools
            .omc()
            .current_dir(work)
            .env("OPENMODELICALIBRARY", env::join_paths(paths)?)
            .env(
                "MAKEFLAGS",
                env::var_os("MAKEFLAGS").unwrap_or_else(|| "-j2".into()),
            )
            .arg("build.mos"),
    )?;
    let binary = work.join("OverlapRecovery");
    ensure!(
        binary.is_file(),
        "OpenModelica did not produce a simulator\n{}\n{}",
        String::from_utf8_lossy(&built.stdout),
        String::from_utf8_lossy(&built.stderr)
    );
    let version = build::run(tools.omc().arg("--version"))?;
    let description = format!(
        "{}, 64-bit real, DASSL tolerance 1e-9",
        std::str::from_utf8(&version.stdout)?.trim()
    );
    let mut run = Command::new(binary);
    run.current_dir(work)
        .arg(format!(
            "-override=radius={RADIUS},initialDistance={DISTANCE},mass={MASS}"
        ))
        .arg("-noEventEmit");
    Ok((run, description))
}

fn mujoco_xml() -> String {
    let center = DISTANCE / 2.0;
    format!(
        r#"<mujoco model="overlap-recovery">
  <option gravity="0 0 0" timestep="{DT}" integrator="Euler" solver="Newton" iterations="100" tolerance="1e-10"/>
  <default><geom type="sphere" size="{RADIUS}" mass="{MASS}" friction="0 0 0" condim="1" margin="0" gap="0" solref=".02 1" solimp=".9 .95 .001 .5 2"/></default>
  <worldbody>
    <body name="a" pos="-{center} 0 0"><freejoint/><geom/></body>
    <body name="b" pos="{center} 0 0"><freejoint/><geom/></body>
  </worldbody>
</mujoco>"#
    )
}

fn record(
    command: &mut Command,
    output: &Path,
    repeats: u32,
    label: &str,
    description: Option<String>,
) -> Result<ResultRow> {
    let path = output.join(format!("{label}-state.csv"));
    let mut samples = Vec::new();
    let mut implementation = String::new();
    for _ in 0..repeats {
        let start = Instant::now();
        let result = process::run(command, b"", RUN_TIMEOUT)?;
        samples.push(start.elapsed().as_secs_f64() * 1000.0);
        if description.is_none() {
            fs::write(&path, &result.stdout)?;
            implementation = String::from_utf8(result.stderr)?.trim().to_string();
        }
    }
    let rows = trajectory(&path)?;
    let mut csv = csv::Writer::from_path(output.join(format!("{label}-trajectory.csv")))?;
    csv.write_record([
        "time_s",
        "gap_m",
        "peak_body_speed_m_s",
        "peak_body_displacement_speed_m_s",
        "momentum_drift_kg_m_s",
    ])?;
    for row in &rows {
        csv.serialize((
            row.time,
            row.gap,
            row.speed,
            row.displacement_speed,
            row.momentum_drift,
        ))?;
    }
    csv.flush()?;
    println!("{label:16} {:9.3} ms median process time", median(&samples));
    Ok(ResultRow {
        implementation: description.unwrap_or(implementation),
        initial_gap_m: rows[0].gap,
        gap_m_by_time_s: [1, 5, 10, 25, 50, 100, 200, 400, 1000, STEPS]
            .into_iter()
            .map(|i| (format!("{:?}", rows[i].time), rows[i].gap))
            .collect(),
        first_sample_with_gap_at_least_minus_1mm_s: rows
            .iter()
            .find(|row| row.gap >= THRESHOLD)
            .map(|row| row.time),
        peak_sampled_speed_m_s: rows.iter().map(|row| row.speed).fold(0.0, f64::max),
        peak_displacement_speed_m_s: rows
            .iter()
            .map(|row| row.displacement_speed)
            .fold(0.0, f64::max),
        integral_of_peak_body_speed_m: rows
            .windows(2)
            .map(|two| DT * (two[0].speed + two[1].speed) / 2.0)
            .sum(),
        max_momentum_drift_kg_m_s: rows
            .iter()
            .map(|row| row.momentum_drift)
            .fold(0.0, f64::max),
        process_wall_ms: Timings {
            median: median(&samples),
            samples,
        },
    })
}

fn trajectory(path: &Path) -> Result<Vec<Row>> {
    let mut reader = csv::Reader::from_path(path)?;
    let header = reader.headers()?.clone();
    let column = |name: &str| {
        header
            .iter()
            .position(|item| item == name)
            .with_context(|| format!("missing CSV column {name}"))
    };
    let time = column("time")?;
    let mut state_columns = [[0; 3]; 4];
    for (slots, name) in state_columns.iter_mut().zip(["xA", "xB", "vA", "vB"]) {
        for (axis, slot) in slots.iter_mut().enumerate() {
            *slot = column(&format!("{name}[{}]", axis + 1))?;
        }
    }
    let mut samples = vec![None; STEPS + 1];
    for record in reader.records() {
        let record = record?;
        let clock: f64 = record[time].parse()?;
        ensure!(clock.is_finite(), "nonfinite timestamp");
        let index = (clock / DT).round();
        if !(0.0..=STEPS as f64).contains(&index) || (clock - index * DT).abs() > 1e-9 {
            continue;
        }
        let mut vectors = [[0.0_f64; 3]; 4];
        for (vector, columns) in vectors.iter_mut().zip(state_columns) {
            for (value, column) in vector.iter_mut().zip(columns) {
                *value = record[column].parse()?;
                ensure!((*value).is_finite(), "nonfinite sphere state at t={clock}");
            }
        }
        let [x_a, x_b, v_a, v_b] = vectors;
        samples[index as usize] = Some(State {
            positions: [x_a, x_b],
            velocities: [v_a, v_b],
        });
    }
    let samples = samples
        .into_iter()
        .enumerate()
        .map(|(index, sample)| {
            sample.with_context(|| format!("missing sample at t={}", index as f64 * DT))
        })
        .collect::<Result<Vec<_>>>()?;
    let initial = samples[0];
    ensure!(
        norm(sub(initial.positions[0], [-DISTANCE / 2.0, 0.0, 0.0])) <= 1e-6
            && norm(sub(initial.positions[1], [DISTANCE / 2.0, 0.0, 0.0])) <= 1e-6
            && norm(initial.velocities[0]).hypot(norm(initial.velocities[1])) <= 1e-9,
        "initial state differs from the shared fixture"
    );
    Ok(samples
        .iter()
        .enumerate()
        .map(|(i, state)| {
            let [a, b] = state.positions;
            let prev = samples[i.saturating_sub(1)].positions;
            Row {
                time: i as f64 * DT,
                gap: norm(sub(a, b)) - 2.0 * RADIUS,
                speed: norm(state.velocities[0]).max(norm(state.velocities[1])),
                displacement_speed: norm(sub(a, prev[0])).max(norm(sub(b, prev[1]))) / DT,
                momentum_drift: norm(sub(momentum(*state), momentum(initial))),
            }
        })
        .collect())
}

fn sub(a: [f64; 3], b: [f64; 3]) -> [f64; 3] {
    std::array::from_fn(|i| a[i] - b[i])
}

fn momentum(state: State) -> [f64; 3] {
    std::array::from_fn(|i| MASS * (state.velocities[0][i] + state.velocities[1][i]))
}
