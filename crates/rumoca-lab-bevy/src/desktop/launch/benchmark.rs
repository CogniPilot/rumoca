//! Measure committed simulation time at the same frame boundary as the HUD.
mod stages;
use super::{Catalog, Picker, Screen, instruments, live::Runtime};
use bevy::{diagnostic::DiagnosticsStore, prelude::*, render::diagnostic::RenderDiagnosticsPlugin};
use rumoca_lab::actions::{Id, Phase};
use rumoca_lab::timing::placement::Cadence;
use serde_json::json;
use std::{
    collections::BTreeMap,
    time::{Duration, Instant},
};

#[derive(clap::Args)]
pub struct Settings {
    /// Run a local placement and report rendered throughput after two seconds of warmup
    #[arg(long = "benchmark", value_name = "SECONDS", requires = "entity",
        value_parser = clap::value_parser!(u32).range(1..=3600),
        conflicts_with_all = ["check_placements", "prepare_session", "prepare_catalog", "multiplayer", "fleet"])]
    pub seconds: Option<u32>,
    /// Simulation speed from the shared graphics settings
    #[arg(long, requires = "seconds")]
    speed: Option<String>,
    /// Graphics quality from the shared graphics settings
    #[arg(long, requires = "seconds")]
    quality: Option<String>,
    /// Enable Bevy render pass diagnostics during a benchmark
    #[arg(long, requires = "seconds")]
    gpu_timings: bool,
    /// Measure without waiting for vertical refresh where supported
    #[arg(long, requires = "seconds")]
    pub uncapped: bool,
}

impl Settings {
    pub fn configure(
        &self,
        app: &mut App,
        p: &mut Picker,
        boot: Instant,
    ) -> rumoca_lab_bevy::Result<()> {
        let Some(duration) = self.seconds else {
            return Ok(());
        };
        // A noninteractive run accepts the default appearance on editor placements.
        if p.screen == Screen::Editor {
            p.screen = Screen::Running;
        }
        let preferences = &mut p.overlay.preferences;
        for (id, requested) in [(Id::Speed, &self.speed), (Id::Quality, &self.quality)] {
            if let Some(value) = requested {
                preferences.select(id, value);
                if preferences.value(id) != value {
                    return Err(format!("Unsupported benchmark setting {id:?}={value}").into());
                }
            }
        }
        app.insert_resource(Benchmark {
            boot,
            duration: Duration::from_secs(duration.into()),
            ready: None,
            sample: None,
            passes: default(),
            stages: default(),
        })
        .add_systems(First, measure.before(instruments::meter::begin));
        Ok(())
    }

    pub fn diagnostics(&self, app: &mut App) {
        if self.gpu_timings {
            app.add_plugins(RenderDiagnosticsPlugin);
            let stages = app.world().resource::<Benchmark>().stages.clone();
            stages::install(app, stages);
            app.add_systems(Last, record_passes);
        }
    }
}

#[derive(Resource)]
pub struct Benchmark {
    boot: Instant,
    duration: Duration,
    ready: Option<Instant>,
    sample: Option<Sample>,
    stages: stages::Stages,
    passes: BTreeMap<String, (f64, u32)>,
}

pub(super) struct Sample {
    start: Instant,
    last: Instant,
    first_time: f64,
    last_time: f64,
    intervals: Vec<f64>,
    updates: usize,
    last_update: Instant,
    hold: Duration,
    jobs: u32,
    dispatch: f64,
    control: f64,
    solve: f64,
    io: f64,
}

impl Sample {
    pub(super) fn new(now: Instant, time: f64) -> Self {
        Self {
            start: now,
            last: now,
            first_time: time,
            last_time: time,
            intervals: Vec::new(),
            updates: 0,
            last_update: now,
            hold: Duration::ZERO,
            jobs: 0,
            dispatch: 0.,
            control: 0.,
            solve: 0.,
            io: 0.,
        }
    }

    pub(super) fn frame(&mut self, now: Instant, time: f64) {
        self.intervals.push((now - self.last).as_secs_f64() * 1000.);
        self.last = now;
        self.hold = self.hold.max(now - self.last_update);
        if time > self.last_time {
            self.last_update = now;
            self.updates += 1;
        }
        self.last_time = time;
    }

    pub(super) fn cadence(&mut self) -> Cadence {
        Cadence::measure(&mut self.intervals, self.last_time - self.first_time)
    }

    fn result(&mut self) -> serde_json::Value {
        let stats = self.cadence();
        let wall = (self.last - self.start).as_secs_f64();
        let advance = self.last_time - self.first_time;
        let average = |sum| (self.jobs > 0).then(|| sum / f64::from(self.jobs));
        json!({
            "wallSeconds": wall, "simSeconds": advance, "realTime": stats.realtime,
            "fps": stats.fps, "updatesPerSecond": self.updates as f64 / wall,
            "frameP95Ms": stats.p95_ms,
            "longestHoldMs": self.hold.as_secs_f64()*1000.,
            "dispatchMs":average(self.dispatch), "controlMs":average(self.control),
            "jobs": self.jobs, "solveMs": average(self.solve), "readbackMs": average(self.io),
        })
    }
}

fn record_passes(mut bench: ResMut<Benchmark>, store: Res<DiagnosticsStore>) {
    if bench.sample.is_none() {
        return;
    }
    for d in store.iter() {
        let path = d.path().as_str();
        if (path.ends_with("elapsed_gpu") || path.ends_with("elapsed_cpu"))
            && let Some(value) = d.value()
        {
            let stat = bench.passes.entry(path.into()).or_default();
            stat.0 += value;
            stat.1 += 1;
        }
    }
}

fn measure(
    mut bench: ResMut<Benchmark>,
    p: Res<Picker>,
    c: Res<Catalog>,
    runtime: Res<Runtime>,
    window: Single<&Window>,
    mut exit: MessageWriter<AppExit>,
) {
    let now = Instant::now();
    if p.screen != Screen::Running || p.paused || p.overlay.timeline {
        error!("Benchmark interrupted");
        exit.write(AppExit::error());
        return;
    }
    if let Some(session) = &runtime.session {
        session.drain_timings(|end, job| {
            if let Some(sample) = &mut bench.sample
                && end >= sample.start
            {
                sample.jobs += 1;
                sample.dispatch += f64::from(job.work.time(Phase::Input));
                sample.control += f64::from(job.work.time(Phase::Control));
                sample.solve += f64::from(job.work.time(Phase::Solve));
                sample.io += f64::from(job.work.time(Phase::Io));
            }
        });
    }
    if runtime.time <= 0. {
        if bench.ready.is_some() || now - bench.boot >= Duration::from_secs(180) {
            error!("Placement restarted or failed to advance");
            exit.write(AppExit::error());
        }
        return;
    }
    let ready = *bench.ready.get_or_insert(now);
    if now - ready < Duration::from_secs(2) {
        return;
    }
    let duration = bench.duration;
    let Some(sample) = &mut bench.sample else {
        bench.stages.reset();
        bench.sample = Some(Sample::new(now, runtime.time));
        return;
    };
    if runtime.time < sample.last_time {
        error!("Placement clock moved backwards");
        exit.write(AppExit::error());
        return;
    }
    sample.frame(now, runtime.time);
    if now - sample.start >= duration {
        let mut result = sample.result();
        describe(&mut result, &bench, &p, &c, &window);
        println!("{result}");
        exit.write(AppExit::Success);
    }
}

fn describe(
    data: &mut serde_json::Value,
    bench: &Benchmark,
    p: &Picker,
    c: &Catalog,
    window: &Window,
) {
    let world = &c.worlds[p.world];
    let fidelity = p
        .selected_fidelity(c)
        .map_or_else(|| "full".to_owned(), |f| f.label().id);
    let passes: BTreeMap<_, _> = bench
        .passes
        .iter()
        .map(|(k, (sum, n))| (k, sum / f64::from(*n)))
        .collect();
    data["world"] = json!(world.id);
    data["entity"] = json!(c.entities[p.entity].id);
    data["spawn"] = json!(world.spawn_points[p.point].id);
    data["fidelity"] = json!(fidelity);
    data["requested"] = json!(p.overlay.speed());
    data["quality"] = json!(p.overlay.preferences.value(Id::Quality));
    data["renderer"] = json!(format!("{:?}", p.renderer));
    data["width"] = json!(window.physical_width());
    data["height"] = json!(window.physical_height());
    data["firstFrameMs"] = json!(bench.ready.map(|t| (t - bench.boot).as_secs_f64() * 1000.));
    data["passMs"] = json!(passes);
    data["stageMs"] = bench.stages.report();
    data["presentMode"] = json!(format!("{:?}", window.present_mode));
}

#[cfg(test)]
mod tests {
    use super::super::options::Options;
    use super::*;
    use clap::Parser;

    #[test]
    fn repeated_states_count_as_frames_only() {
        let t = Instant::now();
        let mut sample = Sample::new(t, 5.);
        sample.frame(t + Duration::from_millis(10), 5.1);
        sample.frame(t + Duration::from_millis(20), 5.1);
        sample.frame(t + Duration::from_millis(60), 5.1);
        sample.frame(t + Duration::from_millis(100), 5.2);
        let metrics = sample.result();
        assert_eq!(metrics["fps"], 40.);
        assert_eq!(metrics["updatesPerSecond"], 20.);
        assert_eq!(metrics["frameP95Ms"], 40.);
        assert_eq!(metrics["longestHoldMs"], 90.);
        assert!(metrics["solveMs"].is_null());
        assert!((metrics["realTime"].as_f64().unwrap() - 2.).abs() < 1e-9);
    }

    #[test]
    fn local_benchmarks_respect_shared_speed_and_quality_options() {
        let parse = |args: &[&str]| {
            Options::try_parse_from(
                ["rumoca-lab-bevy", "--world", "Ocean", "--entity", "Hobie16"]
                    .into_iter()
                    .chain(args.iter().copied()),
            )
        };
        assert!(parse(&["--speed", "32"]).is_err());
        assert!(parse(&["--benchmark", "0"]).is_err());
        assert!(parse(&["--benchmark", "5", "--fleet", "2"]).is_err());
        let opts = parse(&["--benchmark", "12", "--quality", "high", "--speed", "32"]).unwrap();
        let mut picker = Picker {
            screen: Screen::Editor,
            ..default()
        };
        opts.benchmark
            .configure(&mut App::new(), &mut picker, Instant::now())
            .unwrap();
        assert!(picker.screen == Screen::Running);
        assert_eq!(picker.overlay.speed(), 32.);
        assert_eq!(picker.overlay.preferences.value(Id::Quality), "high");
        let bad = parse(&["--benchmark", "5", "--speed", "42"]).unwrap();
        assert!(
            bad.benchmark
                .configure(&mut App::new(), &mut picker, Instant::now())
                .is_err()
        );
    }
}
