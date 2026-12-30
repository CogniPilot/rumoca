//! Nonblocking adapter to the existing Rumoca simulation session protocol.
pub(super) mod formation;
mod frames;
mod playback;
mod wire;
use super::{
    binding::Binding,
    catalog::{Point, Tile},
};
use frames::Frames;
use rumoca_core::is_plain_class_path;
use rumoca_lab::scenery::{Scenery, placement_rows, shore::Shore};
use rumoca_lab::{
    OutputQuery, Outputs,
    actions::Phase,
    placement::{SCENARIO, SPAWN},
    timing::{Measurement, Work},
};
use serde_json::{Value, json};
use std::{
    io::{self, BufReader, Write},
    process::{Child, ChildStdin, ChildStdout, Stdio},
    sync::{
        Arc, Mutex,
        mpsc::{self, Receiver, SyncSender},
    },
    thread,
    time::{Duration, Instant},
};

#[derive(Default)]
pub struct Request {
    pub inputs: Vec<(String, f64)>,
    pub weather: Vec<(String, f64)>,
    pub stores: formation::Triggers,
    pub speed: f64,
    pub profile: bool,
    pub reset: bool,
}
pub struct Frame {
    pub team: Option<formation::Snapshot>,
    pub time: f64,
    pub values: Vec<f64>,
    pub groups: Option<Vec<rumoca_lab::instances::Set>>,
    pub instances: Vec<f64>,
    pub points: Vec<f32>,
    pub boxes: Vec<[f64; 7]>,
    pub input_names: Option<Vec<String>>,
    pub surface: Option<rumoca_lab::water::Surface>,
}

type Reply = Result<Frame, String>;

fn fill<const N: usize>(
    (prefix, tail): ([&str; N], &str),
    fields: [impl std::fmt::Display; N],
) -> String {
    use std::fmt::Write;
    let mut source = String::new();
    for (text, value) in prefix.into_iter().zip(fields) {
        write!(source, "{text}{value}").unwrap();
    }
    source.push_str(tail);
    source
}

impl Point {
    pub fn compass(&self) -> f32 {
        self.heading.unwrap_or_else(|| {
            super::view::tile_spawn::project(0., 0., 0., 0., 0., 0., 0., 0.).compass
        })
    }

    pub(super) fn scene(&self, binding: &Binding) -> io::Result<String> {
        let [east, north, up] = self.position;
        let heading = self.compass();
        let invalid = || io::Error::new(io::ErrorKind::InvalidData, "Invalid catalog placement");
        if ![east, north, up, heading].into_iter().all(f32::is_finite) {
            return Err(invalid());
        }
        let pose = fill(SPAWN, [east, north, up, heading]);
        let mut settings = String::new();
        let physics = binding.physics().ok_or_else(invalid)?;
        for (name, value) in &physics.parameters {
            if !super::fidelity::valid_parameter(name, value) {
                return Err(invalid());
            }
            settings.push_str(&format!(",{name}{value}"));
        }
        let base = match binding {
            Binding::Preset {
                model, world: None, ..
            } if is_plain_class_path(model) => {
                let scenario = rumoca_core::top_level_last_segment(model);
                let mut args = pose;
                if let Some(parameters) = self.scenario_parameters.get(scenario) {
                    for (name, value) in parameters {
                        if physics.parameters.contains_key(name)
                            || !is_plain_class_path(name)
                            || !value.is_finite()
                            || matches!(name.as_str(), "positionENU" | "heading")
                        {
                            return Err(invalid());
                        }
                        args.push_str(&format!(",{name}={value}"));
                    }
                }
                format!("{model}({args}{settings})")
            }
            Binding::Preset {
                model,
                world: Some(world),
                ..
            } if is_plain_class_path(model) && is_plain_class_path(world) => {
                format!("{model}(redeclare model Environment = {world},{pose}{settings})")
            }
            Binding::Standalone { world, system, .. }
                if is_plain_class_path(world) && is_plain_class_path(system) =>
            {
                fill(SCENARIO, [world, system, &pose, &settings])
            }
            _ => return Err(invalid()),
        };
        let profile = match binding.rk4_step() {
            Some(step) if step.is_finite() && step > 0. => format!(
                "  annotation(__rumoca(Solver(FixedStep={step})),experiment(Solver=\"fixed-step\"));\n"
            ),
            Some(_) => return Err(invalid()),
            None => String::new(),
        };
        Ok(format!(
            "model PlacementScene\n  extends {base};\n{profile}end PlacementScene;\n"
        ))
    }
}

pub struct Session {
    _children: Vec<Process>,
    command: SyncSender<Request>,
    timings: Mutex<Receiver<(Instant, Measurement)>>,
    frames: Arc<Mutex<Frames>>,
    worker: thread::JoinHandle<()>,
}
impl Session {
    pub fn open(
        catalog: &super::Catalog,
        picker: &super::Picker,
        binding: &Binding,
        point: &Point,
        outputs: Outputs,
    ) -> io::Result<Self> {
        let (child, mut port) = Process::spawn(
            catalog,
            picker,
            binding,
            point,
            picker.selected_fidelity(catalog),
        )?;
        let solids = obstacles(&catalog.worlds[picker.world].tiles);
        let shore = catalog.worlds[picker.world].shore.clone();
        Ok(Self::launch(vec![child], move |rx, output, tx| {
            port.run(outputs, solids, shore, rx, output, tx)
        }))
    }
    fn launch(
        children: Vec<Process>,
        run: impl FnOnce(
            Receiver<Request>,
            &Mutex<Frames>,
            SyncSender<(Instant, Measurement)>,
        ) -> io::Result<()>
        + Send
        + 'static,
    ) -> Self {
        let (tx, timings) = mpsc::sync_channel(256);
        let (command, rx) = mpsc::sync_channel(1);
        let frames = Arc::new(Mutex::new(Frames::default()));
        let output = Arc::clone(&frames);
        let worker = thread::spawn(move || {
            if let Err(err) = run(rx, &output, tx) {
                output.lock().unwrap().offer(Err(err.to_string()), false);
            }
        });
        Self {
            _children: children,
            command,
            timings: Mutex::new(timings),
            frames,
            worker,
        }
    }
    pub fn poll(&self) -> Option<Reply> {
        self.frames.lock().ok()?.take().or_else(|| {
            self.worker
                .is_finished()
                .then(|| Err("Modelica session stopped".into()))
        })
    }
    pub fn drain_timings(&self, mut record: impl FnMut(Instant, Measurement)) {
        if let Ok(stream) = self.timings.lock() {
            for (end, sample) in stream.try_iter() {
                record(end, sample);
            }
        }
    }
    pub fn control(&self, request: Request) -> bool {
        if !request.reset {
            return self.command.try_send(request).is_ok();
        }
        let mut frames = self.frames.lock().unwrap();
        if self.command.try_send(request).is_err() {
            return false;
        }
        frames.reset();
        true
    }
}
fn obstacles(tiles: &[Tile]) -> Vec<[f64; 7]> {
    tiles
        .iter()
        .flat_map(|tile| tile.obstacles.iter().copied())
        .collect()
}

struct Process {
    _source: tempfile::TempDir,
    child: Mutex<Child>,
}

impl Process {
    fn spawn(
        catalog: &super::Catalog,
        picker: &super::Picker,
        binding: &Binding,
        point: &Point,
        fidelity: Option<&super::fidelity::Fidelity>,
    ) -> io::Result<(Self, Port)> {
        let source = tempfile::tempdir()?;
        let scene =
            super::prepared::Manifest::for_launch(catalog, picker, point, binding, fidelity)?;
        let setup = &picker.hardware;
        let mut child = super::prepared::command(
            &catalog.host,
            &scene,
            source.path(),
            binding,
            setup.image(&scene),
        )?
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()?;
        let stdin = child.stdin.take().unwrap();
        let stdout = child.stdout.take().unwrap();
        Ok((
            Self {
                _source: source,
                child: Mutex::new(child),
            },
            Port {
                watch: setup.watch(&scene),
                writer: stdin,
                reader: BufReader::new(stdout),
                reply: String::new(),
                batch: Vec::new(),
            },
        ))
    }
}
impl Drop for Process {
    fn drop(&mut self) {
        if let Ok(child) = self.child.get_mut() {
            let _ = child.kill();
            let _ = child.wait();
        }
    }
}

struct Step {
    dt: f64,
    started: Instant,
    profile: Option<(Duration, Instant, Instant)>,
}

impl Step {
    fn finish(self, clock: &mut playback::Playback, timings: &SyncSender<(Instant, Measurement)>) {
        let end = Instant::now();
        clock.observe(self.dt, end - self.started);
        let Some((budget, solve, readback)) = self.profile else {
            return;
        };
        let mut work = Work::default();
        work.record(Phase::Input, solve - self.started);
        work.record(Phase::Solve, readback - solve);
        work.record(Phase::Io, end - readback);
        // Only telemetry may be dropped if presentation stalls.
        let _ = timings.try_send((end, Measurement::job(work, budget)));
    }
}

struct Port {
    watch: Option<super::hardware::Watch>,
    reply: String,
    batch: Vec<u8>,
    writer: ChildStdin,
    reader: BufReader<ChildStdout>,
}
impl Port {
    fn read(&mut self, event: &str) -> io::Result<Value> {
        let response: Value = serde_json::from_str(self.line()?)?;
        if response["event"] != event {
            return Err(io::Error::other(
                response["message"]
                    .as_str()
                    .unwrap_or("Invalid simulation reply")
                    .to_owned(),
            ));
        }
        Ok(response)
    }
    fn setup(
        &mut self,
        outputs: Outputs,
        solids: Vec<[f64; 7]>,
    ) -> io::Result<(Scenery, Vec<String>, OutputQuery)> {
        let hello = self.read("hello")?;
        if hello["protocol_version"] != 1 {
            return Err(io::Error::other("Unsupported Rumoca session protocol"));
        }
        if hello["measure_step"] != true {
            self.watch = None;
        }
        writeln!(self.writer, "{}", json!({"command":"input_names"}))?;
        let inputs = self.read("input_names")?;
        let inputs: Vec<String> =
            serde_json::from_value(inputs["names"].clone()).map_err(io::Error::other)?;
        let capacity = placement_rows(inputs.iter().map(String::as_str));
        let radius = if capacity > 0 {
            self.samples(&["sceneryRadius".into()])
                .map_err(io::Error::other)?[0]
        } else {
            None
        };
        let count = if let Some(name) = outputs.link_count_query() {
            writeln!(
                self.writer,
                "{}",
                json!({"command":"values","names":[name]})
            )?;
            self.read("values")?["values"][0].as_f64()
        } else {
            None
        };
        let names = outputs
            .for_inputs(count, &inputs)
            .map_err(io::Error::other)?;
        Ok((
            Scenery::build(capacity, solids)
                .and_then(|page| page.with_radius(radius))
                .map_err(io::Error::other)?,
            inputs,
            names,
        ))
    }
    fn samples(&mut self, names: &[String]) -> Result<Vec<Option<f64>>, String> {
        writeln!(self.writer, "{}", json!({"command":"values","names":names}))
            .map_err(|e| e.to_string())?;
        self.observe()
            .map(|(_, row)| row)
            .map_err(|e| e.to_string())
    }

    fn run(
        &mut self,
        outputs: Outputs,
        solids: Vec<[f64; 7]>,
        shore: Shore,
        rx: Receiver<Request>,
        frames: &Mutex<Frames>,
        timings: SyncSender<(Instant, Measurement)>,
    ) -> io::Result<()> {
        let mut water = rumoca_lab::water::Sampler::new(outputs.wake);
        let (mut scenery, inputs, mut fields) = self.setup(outputs, solids)?;
        let mut contacts = shore.bind(&inputs, &mut fields).map_err(io::Error::other)?;
        let mut input_names = Some(inputs);
        let mut clock = playback::Playback::default();
        let mut pending: Option<Step> = None;
        let query = json!({"command":"values","names":fields.names}).to_string();
        loop {
            writeln!(self.writer, "{query}")?;
            let (time, row) = self.observe()?;
            let mut values = fields.decode(row).map_err(io::Error::other)?;
            contacts.observe(&mut values).map_err(io::Error::other)?;
            let instances = fields.split_instances(&mut values);
            let points = fields.split_paths(&mut values).map_err(io::Error::other)?;
            let point = values
                .first_chunk::<3>()
                .copied()
                .ok_or_else(|| io::Error::other("Missing placement position"))?;
            let terminal = fields.is_terminal(&values);
            let surface = water
                .read(time, point, |names| self.samples(names))
                .map_err(io::Error::other)?;
            frames.lock().unwrap().offer(
                Ok(Frame {
                    team: None,
                    time,
                    values,
                    groups: input_names.as_ref().map(|_| fields.instances().to_vec()),
                    instances,
                    points,
                    boxes: scenery.active().to_vec(),
                    input_names: input_names.take(),
                    surface,
                }),
                pending.is_none(),
            );
            if let Some(step) = pending.take() {
                step.finish(&mut clock, &timings);
            }
            let Some((request, dt)) = clock.next(&rx, terminal) else {
                break;
            };
            if request.reset {
                writeln!(self.writer, "{}", json!({"command":"reset"}))?;
                self.read("ok")?;
                scenery.reset();
                contacts.reset();
                water.reset();
                continue;
            }
            let started = Instant::now();
            let mut inputs = request.inputs.clone();
            scenery
                .update(point, &mut inputs)
                .map_err(io::Error::other)?;
            contacts.append(&mut inputs);
            if !inputs.is_empty() {
                writeln!(
                    self.writer,
                    "{}",
                    json!({"command":"set_inputs","inputs":inputs})
                )?;
                self.read("ok")?;
            }
            let solve = request.profile.then(Instant::now);
            let step = self.step_command(dt);
            serde_json::to_writer(&mut self.writer, &step)?;
            writeln!(self.writer)?;
            self.read_step()?;
            pending = Some(Step {
                dt,
                started,
                profile: solve.map(|solve| {
                    (
                        Duration::from_secs_f64(dt / request.speed),
                        solve,
                        Instant::now(),
                    )
                }),
            });
        }
        Ok(())
    }
}

#[test]
fn placement_binds_the_model_step_to_the_scene_identity() {
    let scene = |rk4_step| {
        Point::default().scene(&Binding::Preset {
            model: "Example".into(),
            world: None,
            physics: super::binding::Physics {
                rk4_step,
                ..Default::default()
            },
        })
    };
    assert!(!scene(None).unwrap().contains("FixedStep"));
    assert!(scene(Some(0.005)).unwrap().contains("FixedStep=0.005"));
    assert!(scene(Some(f64::NAN)).is_err());
    assert!(scene(Some(-0.1)).is_err());
}

#[test]
fn standalone_placement_keeps_modifiers_in_the_system_and_solver_on_the_scene() {
    use super::{binding::Physics, fidelity::Parameter};
    let physics = Physics {
        rk4_step: Some(0.01),
        parameters: [(
            "pilot".into(),
            Parameter::Component([("enabled".into(), Parameter::Flag(true))].into()),
        )]
        .into(),
    };
    let system = Binding::Standalone {
        world: "City.World".into(),
        system: "Drone.System".into(),
        physics,
    };
    let point = Point {
        position: [1., -2., 3.5],
        heading: Some(0.),
        ..Default::default()
    };
    assert_eq!(
        point.scene(&system).unwrap(),
        concat!(
            "model PlacementScene\n",
            "  extends Rumoca.Simulation.Robotics.Scenario(redeclare model Environment = City.World,\n",
            "    redeclare model PlatformType = Drone.System, system(spawn(positionENU={1,-2,3.5},heading=0),pilot(enabled=true)));\n",
            "  annotation(__rumoca(Solver(FixedStep=0.01)),experiment(Solver=\"fixed-step\"));\n",
            "end PlacementScene;\n",
        )
    );
}

#[test]
fn placement_keeps_enu_axes_and_rejects_non_model_inputs() {
    let preset = |name: &str| Binding::Preset {
        model: name.into(),
        world: None,
        physics: Default::default(),
    };
    let mut point = Point {
        position: [1455., -1621., 7.75],
        heading: Some(0.),
        ..Default::default()
    };
    assert!(
        point
            .scene(&preset("City.Drive"))
            .unwrap()
            .contains("extends City.Drive(positionENU={1455,-1621,7.75},heading=0)")
    );
    assert!(point.scene(&preset("City.Drive(); end M")).is_err());
    let system = Binding::Standalone {
        world: "City.World".into(),
        system: "Drone.System".into(),
        physics: Default::default(),
    };
    let scene = point.scene(&system).unwrap();
    assert!(scene.contains("redeclare model Environment = City.World"));
    assert!(scene.contains("redeclare model PlatformType = Drone.System"));
    assert!(scene.contains("system(spawn(positionENU={1455,-1621,7.75},heading=0))"));
    point.heading = None;
    let fallback = std::f32::consts::FRAC_PI_2;
    let scene = point.scene(&system).unwrap();
    assert!(scene.contains(&format!("heading={fallback}")));
    point.heading = Some(f32::NAN);
    assert!(point.scene(&system).is_err());
    point.heading = Some(0.);
    assert!(point.scene(&Binding::Missing(vec![])).is_err());
    point
        .scenario_parameters
        .insert("Drive".into(), [("speed".into(), 12.)].into());
    assert!(
        point
            .scene(&preset("City.Drive"))
            .unwrap()
            .contains(",speed=12)")
    );
    assert!(!point.scene(&preset("City.Walk")).unwrap().contains("speed"));
    point
        .scenario_parameters
        .insert("Drive".into(), [("x); end M".into(), 0.)].into());
    assert!(point.scene(&preset("City.Drive")).is_err());
    point.scenario_parameters.clear();
    point.position[0] = f32::INFINITY;
    assert!(point.scene(&preset("City.Drive")).is_err());
}
