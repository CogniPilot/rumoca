//! Nonblocking adapter to the existing Rumoca simulation session protocol.
mod playback;
use super::{
    binding::Binding,
    catalog::{Point, Tile},
};
use rumoca_core::is_plain_class_path;
use rumoca_view::Outputs;
use rumoca_view::scenery::{Scenery, placement_rows};
use serde_json::{Value, json};
use std::{
    io::{self, BufRead, BufReader, Write},
    process::{Child, ChildStdin, ChildStdout, Stdio},
    sync::{
        Arc, Mutex,
        mpsc::{self, Receiver, SyncSender},
    },
    thread,
};

#[derive(Default)]
pub struct Request {
    pub inputs: Vec<(String, f64)>,
    pub speed: f64,
    pub reset: bool,
}
pub struct Frame {
    pub time: f64,
    pub values: Vec<f64>,
    pub input_names: Option<Vec<String>>,
}

type Reply = Result<Frame, String>;

impl Point {
    pub fn compass(&self) -> f32 {
        self.heading.unwrap_or(std::f32::consts::FRAC_PI_2)
    }

    pub(super) fn scene(&self, binding: &Binding) -> io::Result<String> {
        let [east, north, up] = self.position;
        let heading = self.compass();
        let invalid = || io::Error::new(io::ErrorKind::InvalidData, "Invalid catalog placement");
        if ![east, north, up, heading].into_iter().all(f32::is_finite) {
            return Err(invalid());
        }
        let pose = format!("positionENU={{{east},{north},{up}}},heading={heading}");
        let base = match binding {
            Binding::Preset { model, world: None } if is_plain_class_path(model) => {
                format!("{model}({pose})")
            }
            Binding::Preset {
                model,
                world: Some(world),
            } if is_plain_class_path(model) && is_plain_class_path(world) => {
                format!("{model}(redeclare model Environment = {world},{pose})")
            }
            Binding::Standalone { world, system }
                if is_plain_class_path(world) && is_plain_class_path(system) =>
            {
                format!(
                    "Rumoca.Simulation.Robotics.Scenario(redeclare model Environment = {world},\n    redeclare model PlatformType = {system}, system(spawn({pose})))"
                )
            }
            _ => return Err(invalid()),
        };
        Ok(format!(
            "model PlacementScene\n  extends {base};\nend PlacementScene;\n"
        ))
    }
}

pub struct Session {
    _source: tempfile::TempDir,
    child: Mutex<Child>,
    command: SyncSender<Request>,
    latest: Arc<Mutex<Option<Reply>>>,
    worker: thread::JoinHandle<()>,
}
impl Session {
    pub fn open(
        host: &super::options::Host,
        binding: &Binding,
        point: &Point,
        outputs: Outputs,
        tiles: &[Tile],
    ) -> io::Result<Self> {
        let source = tempfile::tempdir()?;
        let mut child = super::prepared::command(host, &point.scene(binding)?, source.path())?
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()?;
        let stdin = child.stdin.take().unwrap();
        let stdout = child.stdout.take().unwrap();
        let (command, rx) = mpsc::sync_channel(1);
        let latest = Arc::new(Mutex::new(None));
        let output = Arc::clone(&latest);
        let solids = tiles
            .iter()
            .flat_map(|tile| tile.obstacles.iter().copied())
            .collect();
        let worker = thread::spawn(move || {
            let mut port = Port {
                writer: stdin,
                reader: BufReader::new(stdout),
            };
            if let Err(err) = port.run(outputs, solids, rx, &output) {
                *output.lock().unwrap() = Some(Err(err.to_string()));
            }
        });
        Ok(Self {
            _source: source,
            child: Mutex::new(child),
            command,
            latest,
            worker,
        })
    }
    pub fn poll(&self) -> Option<Reply> {
        self.latest.lock().ok()?.take().or_else(|| {
            self.worker
                .is_finished()
                .then(|| Err("Modelica session stopped".into()))
        })
    }
    pub fn control(&self, request: Request) -> bool {
        self.command.try_send(request).is_ok()
    }
}
impl Drop for Session {
    fn drop(&mut self) {
        if let Ok(child) = self.child.get_mut() {
            let _ = child.kill();
            let _ = child.wait();
        }
    }
}

struct Port {
    writer: ChildStdin,
    reader: BufReader<ChildStdout>,
}
impl Port {
    fn read(&mut self, event: &str) -> io::Result<Value> {
        let mut line = String::new();
        if self.reader.read_line(&mut line)? == 0 {
            return Err(io::Error::other(
                "Rumoca stopped. Check the model and source roots.",
            ));
        }
        let response: Value = serde_json::from_str(&line)?;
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
    ) -> io::Result<(Scenery, Vec<String>, Vec<String>)> {
        let hello = self.read("hello")?;
        if hello["protocol_version"] != 1 {
            return Err(io::Error::other("Unsupported Rumoca session protocol"));
        }
        writeln!(self.writer, "{}", json!({"command":"input_names"}))?;
        let inputs = self.read("input_names")?;
        let inputs: Vec<String> =
            serde_json::from_value(inputs["names"].clone()).map_err(io::Error::other)?;
        let capacity = placement_rows(inputs.iter().map(String::as_str));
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
        let names = outputs.bind(count).map_err(io::Error::other)?;
        Ok((
            Scenery::build(capacity, solids).map_err(io::Error::other)?,
            inputs,
            names,
        ))
    }
    fn run(
        &mut self,
        outputs: Outputs,
        solids: Vec<[f64; 7]>,
        rx: Receiver<Request>,
        latest: &Mutex<Option<Reply>>,
    ) -> io::Result<()> {
        let (mut scenery, inputs, names) = self.setup(outputs, solids)?;
        let mut input_names = Some(inputs);
        let mut pacer = rumoca_view::StepPacer::default();
        let mut clock = playback::Playback::default();
        let mut pending: Option<(f64, std::time::Instant)> = None;
        let query = json!({"command":"values","names":names}).to_string();
        loop {
            writeln!(self.writer, "{query}")?;
            let frame = self.read("values")?;
            let mut values = Vec::with_capacity(names.len());
            for (i, key) in names.iter().enumerate() {
                values.push(
                    frame["values"][i]
                        .as_f64()
                        .ok_or_else(|| io::Error::other(format!("Missing output {key}")))?,
                );
            }
            let time = frame["time"]
                .as_f64()
                .ok_or_else(|| io::Error::other("Missing simulation time"))?;
            let point = values
                .first_chunk::<3>()
                .copied()
                .ok_or_else(|| io::Error::other("Missing placement position"))?;
            *latest.lock().unwrap() = Some(Ok(Frame {
                time,
                values,
                input_names: input_names.take(),
            }));
            if let Some((dt, start)) = pending.take() {
                pacer.observe(dt, start.elapsed().as_secs_f64());
            }
            let Some((request, requested)) = clock.next(&rx) else {
                break;
            };
            if request.reset {
                writeln!(self.writer, "{}", json!({"command":"reset"}))?;
                self.read("ok")?;
                scenery.reset();
                continue;
            }
            let start = std::time::Instant::now();
            let mut inputs = request.inputs.clone();
            scenery
                .update(point, &mut inputs)
                .map_err(io::Error::other)?;
            if !inputs.is_empty() {
                writeln!(
                    self.writer,
                    "{}",
                    json!({"command":"set_inputs","inputs":inputs})
                )?;
                self.read("ok")?;
            }
            let dt = pacer.interval(requested);
            writeln!(self.writer, "{}", json!({"command":"step","dt":dt}))?;
            self.read("ok")?;
            pending = Some((dt, start));
        }
        Ok(())
    }
}

#[test]
fn placement_keeps_enu_axes_and_rejects_non_model_inputs() {
    let preset = |name: &str| Binding::Preset {
        model: name.into(),
        world: None,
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
    };
    let scene = point.scene(&system).unwrap();
    assert!(scene.contains("redeclare model Environment = City.World"));
    assert!(scene.contains("redeclare model PlatformType = Drone.System"));
    assert!(scene.contains("system(spawn(positionENU={1455,-1621,7.75},heading=0))"));
    assert!(point.scene(&Binding::Missing(vec![])).is_err());
    point.position[0] = f32::INFINITY;
    assert!(point.scene(&preset("City.Drive")).is_err());
}
