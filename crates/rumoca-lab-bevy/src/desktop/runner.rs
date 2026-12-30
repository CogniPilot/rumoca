use super::terrain::Ground;
use bevy::prelude::*;
use rumoca_adapter_bevy::enu_vector;
use rumoca_lab_bevy::Result;
use serde::Deserialize;
use std::{
    io::{self, BufRead, BufReader, Write},
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    sync::{
        Arc, Mutex,
        mpsc::{self, Receiver, RecvTimeoutError, Sender},
    },
    time::{Duration, Instant},
};

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Frame {
    pub positions: Vec<f32>,
    pub rotations: Vec<f32>,
    pub time: f64,
    pub motion: String,
    pub fallen: bool,
    #[serde(default)]
    contact_centers: Vec<f32>,
    #[serde(default)]
    sole_centers: Vec<f32>,
    #[serde(default)]
    body_contact_centers: Vec<f32>,
}

impl Frame {
    pub fn transforms(&self, count: usize) -> Result<Vec<Transform>> {
        if self.positions.len() != count * 3
            || self.rotations.len() != count * 9
            || !self.time.is_finite()
            || !self
                .positions
                .iter()
                .chain(&self.rotations)
                .all(|value| value.is_finite())
        {
            return Err(io::Error::other("Invalid link poses from the walking runtime").into());
        }
        Ok(self
            .positions
            .chunks_exact(3)
            .zip(self.rotations.chunks_exact(9))
            .map(|(p, r)| {
                let rotation =
                    Mat3::from_cols_array(&[r[0], r[3], r[6], r[1], r[4], r[7], r[2], r[5], r[8]]);
                Transform::from_xyz(p[0], p[1], p[2])
                    .with_rotation(Quat::from_mat3(&rotation).normalize())
            })
            .collect())
    }

    pub fn contact_points(&self) -> impl Iterator<Item = [f32; 3]> + '_ {
        let (first, pelvis, rest) = if self.contact_centers.is_empty() {
            (
                &self.sole_centers[..],
                self.positions.get(..3).unwrap_or_default(),
                &self.body_contact_centers[..],
            )
        } else {
            (
                &self.contact_centers[..],
                self.positions.get(..3).unwrap_or_default(),
                &[][..],
            )
        };
        [first, pelvis, rest]
            .into_iter()
            .flat_map(|part| part.chunks_exact(3).map(|p| [p[0], p[1], p[2]]))
    }
}

pub enum Control {
    Ground(Ground),
    Motion(&'static str),
    Pause(bool),
    Reset,
}

pub struct Reply {
    pub frame: Arc<Frame>,
    pub steps: u32,
    pub terrain_time: Duration,
    pub runner_time: Duration,
}

#[derive(Default)]
struct Snapshot {
    reply: Option<Reply>,
    failure: Option<String>,
}

pub struct Stream {
    child: Child,
    controls: Sender<Control>,
    snapshot: Arc<Mutex<Snapshot>>,
}

impl Stream {
    pub fn new(executable: &Path, policy: PathBuf) -> Result<Self> {
        let mut child = Command::new(executable)
            .arg(policy)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()?;
        let input = child.stdin.take().expect("piped child stdin");
        let output = BufReader::new(child.stdout.take().expect("piped child stdout"));
        let (controls, received) = mpsc::channel();
        let snapshot = Arc::new(Mutex::new(Snapshot::default()));
        let shared = Arc::clone(&snapshot);
        std::thread::spawn(move || {
            if let Err(error) = simulate(input, output, received, &shared) {
                shared.lock().expect("pose mailbox").failure = Some(error.to_string());
            }
        });
        Ok(Self {
            child,
            controls,
            snapshot,
        })
    }

    pub fn send(&self, control: Control) -> Result<()> {
        self.controls
            .send(control)
            .map_err(|err| io::Error::other(err.to_string()).into())
    }

    pub fn poll(&self) -> Result<Option<Reply>> {
        let mut snapshot = self.snapshot.lock().expect("pose mailbox");
        if let Some(error) = snapshot.failure.take() {
            return Err(io::Error::other(error).into());
        }
        Ok(snapshot.reply.take())
    }
}

fn simulate(
    mut input: impl Write,
    mut output: impl BufRead,
    controls: Receiver<Control>,
    snapshot: &Mutex<Snapshot>,
) -> Result<()> {
    const PERIOD: Duration = Duration::from_millis(20);
    let mut ground = None;
    let mut prior: Option<Arc<Frame>> = None;
    let mut action = "reset";
    let mut paused = false;
    let mut next_at = Instant::now();
    loop {
        let control = if ground.is_none() || paused && action != "reset" {
            controls.recv().map_err(|_| RecvTimeoutError::Disconnected)
        } else {
            controls.recv_timeout(next_at.saturating_duration_since(Instant::now()))
        };
        match control {
            Ok(Control::Ground(surface)) => ground = Some(surface),
            Ok(Control::Motion(motion)) if action != "reset" => action = motion,
            Ok(Control::Motion(_)) => {}
            Ok(Control::Pause(value)) => paused = value,
            Ok(Control::Reset) => action = "reset",
            Err(RecvTimeoutError::Disconnected) => return Ok(()),
            Err(RecvTimeoutError::Timeout) => {
                let start = Instant::now();
                let surface = ground.as_ref().expect("terrain before physics starts");
                let planes: Vec<_> = prior
                    .iter()
                    .flat_map(|frame| frame.contact_points())
                    .map(|point| {
                        let height = surface.height(enu_vector(point) + Vec3::Y * 0.2);
                        [0.0, 0.0, 1.0, -height]
                    })
                    .collect();
                let terrain_time = start.elapsed();
                let runner_start = Instant::now();
                let frame = Arc::new(exchange(&mut input, &mut output, action, &planes)?);
                let runner_time = runner_start.elapsed();
                prior = Some(Arc::clone(&frame));
                let mut shared = snapshot.lock().expect("pose mailbox");
                if let Some(previous) = shared.reply.as_mut() {
                    previous.frame = frame;
                    previous.steps += 1;
                    previous.terrain_time += terrain_time;
                    previous.runner_time += runner_time;
                } else {
                    shared.reply = Some(Reply {
                        frame,
                        steps: 1,
                        terrain_time,
                        runner_time,
                    });
                }
                action = "idle";
                if start.saturating_duration_since(next_at) >= PERIOD {
                    next_at = start;
                }
                next_at += PERIOD;
            }
        }
    }
}

fn exchange(
    input: &mut impl Write,
    output: &mut impl BufRead,
    action: &str,
    planes: &[[f32; 4]],
) -> Result<Frame> {
    write!(input, "{action}")?;
    for value in planes.iter().flatten() {
        write!(input, " {value}")?;
    }
    writeln!(input)?;
    input.flush()?;
    let mut line = String::new();
    while output.read_line(&mut line)? != 0 {
        if let Some(json) = line.strip_prefix('@') {
            return Ok(serde_json::from_str(json)?);
        }
        line.clear();
    }
    Err(io::Error::other("Walking runtime ended without returning a pose").into())
}

impl Drop for Stream {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}
