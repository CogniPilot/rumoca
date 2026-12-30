//! Measure a specific local placement at the graphics presets declared by the GUI.
//! Transient settings belong to the trial. Only an explicit Apply changes preferences.
mod display;

use super::{
    Catalog, Picker, Screen, benchmark::Sample, binding::Binding, live::Runtime,
    menu::HARDWARE as H, teams::Mode,
};
use bevy::{prelude::*, window::PresentMode};
use rumoca_lab::{
    actions::{Choice, Id},
    timing::placement::{Cadence, meets_target},
};
use std::time::{Duration, Instant};

#[derive(Clone, Copy)]
pub(super) enum Command {
    Target(u32),
    Run(Option<Mode>),
    Cancel,
    Apply,
}

#[derive(Default)]
pub(super) struct Tuning {
    target: Option<u32>,
    pub selecting: bool,
    trial: Option<Trial>,
    report: Option<Report>,
    failed: bool,
}

impl Tuning {
    fn target(&self) -> u32 {
        self.target.unwrap_or(H.target_hz)
    }

    pub(super) fn active(&self) -> bool {
        self.trial.is_some()
    }
}

#[derive(PartialEq, Eq)]
struct Workload {
    world: usize,
    entity: usize,
    point: usize,
    fidelity: usize,
    renderer: super::RenderMode,
    optimized: bool,
    formation: Option<Mode>,
    others: Vec<String>,
    unarmed: bool,
    sky: &'static str,
    weather: &'static str,
    season: &'static str,
}

impl Workload {
    fn current(p: &Picker) -> Self {
        Self {
            world: p.world,
            entity: p.entity,
            point: p.point,
            fidelity: p.fidelity,
            renderer: p.renderer,
            optimized: p.hardware.optimized,
            formation: p.formation,
            others: p.npc_fidelity.clone(),
            unarmed: p.unarmed,
            sky: p.overlay.preferences.value(Id::Sky),
            weather: p.overlay.preferences.value(Id::Conditions),
            season: p.overlay.preferences.value(Id::Season),
        }
    }

    fn count(&self, c: &Catalog) -> usize {
        if self.formation.is_none() {
            return 1;
        }
        let world = &c.worlds[self.world];
        world
            .traffic
            .iter()
            .find(|t| t.entity == c.entities[self.entity].id && t.id == "circuit")
            .and_then(|t| {
                t.roster(
                    &world.model,
                    self.formation == Some(Mode::Fly),
                    Some(&world.spawn_points[self.point].id),
                )
                .ok()
            })
            .map_or(1, |seats| seats.len())
    }
}

struct ResultRow {
    choice: &'static Choice,
    stats: Cadence,
}

struct Report {
    scene: Workload,
    size: UVec2,
    rows: Vec<ResultRow>,
}

impl Report {
    fn best(&self, target: u32) -> Option<&'static Choice> {
        self.rows
            .iter()
            .find(|r| meets_target(r.stats.p95_ms, r.stats.realtime, target))
            .map(|r| r.choice)
    }
}

struct Trial {
    launch: bool,
    original_point: usize,
    saved_mode: Option<PresentMode>,
    report: Report,
    phase: Phase,
    cancelled: bool,
}

enum Phase {
    Loading(Instant),
    Warming(Instant),
    Sampling(Instant, Sample),
}

impl Trial {
    fn choice(&self) -> &'static Choice {
        Id::Quality
            .widget()
            .choices
            .iter()
            .rev()
            .nth(self.report.rows.len())
            .unwrap()
    }

    fn sample(&mut self, now: Instant, time: f64) -> bool {
        match &mut self.phase {
            Phase::Loading(_) if time > 0. => {
                self.phase = Phase::Warming(now);
                true
            }
            Phase::Warming(start) if (now - *start).as_secs_f64() >= H.warmup => {
                self.phase = Phase::Sampling(now, Sample::new(now, time));
                true
            }
            Phase::Sampling(start, sample) => {
                sample.frame(now, time);
                if (now - *start).as_secs_f64() < H.duration {
                    return false;
                }
                let stats = sample.cadence();
                self.report.rows.push(ResultRow {
                    choice: self.choice(),
                    stats,
                });
                self.phase = Phase::Loading(now);
                true
            }
            _ => false,
        }
    }
}

impl Picker {
    pub(super) fn can_measure(&self, c: &Catalog) -> bool {
        let entity = &c.entities[self.entity];
        self.fleet.is_none()
            && entity.rig.is_none()
            && !entity.files.is_empty()
            && matches!(c.worlds[self.world].bindings.get(&entity.id), Some(b) if !matches!(b, Binding::Missing(_)))
            && !Id::Quality.widget().choices.is_empty()
    }

    pub(super) fn tune(&mut self, command: Command, c: &Catalog) {
        match command {
            Command::Target(hz) if H.targets.contains(&hz) => self.tuning.target = Some(hz),
            Command::Run(mode) if self.can_measure(c) => {
                let point = self.point;
                if let Some(mode) = mode {
                    if self.choose_match(c, mode, None).is_err() {
                        return;
                    }
                }
                self.begin_trial(false, point);
            }
            Command::Cancel if let Some(trial) = &mut self.tuning.trial => trial.cancelled = true,
            Command::Apply if let Some(choice) = self.recommendation() => {
                self.overlay.preferences.select(Id::Quality, choice.value);
                self.screen = Screen::Menu;
            }
            _ => {}
        }
    }

    fn recommendation(&self) -> Option<&'static Choice> {
        let report = self.tuning.report.as_ref()?;
        let mut context = Workload::current(self);
        context.formation = report.scene.formation;
        if context.formation.is_some() {
            context.point = report.scene.point;
        }
        (context == report.scene)
            .then(|| report.best(self.tuning.target()))
            .flatten()
    }

    pub(super) fn scene_report(&self) -> Option<String> {
        let report = self.tuning.report.as_ref()?;
        if report.scene != Workload::current(self) {
            return None;
        }
        let selected = self.overlay.preferences.value(Id::Quality);
        let stats = &report
            .rows
            .iter()
            .find(|r| r.choice.value == selected)?
            .stats;
        let mut text = Id::Cadence
            .caption(false)
            .replace("{fps}", &format!("{:.1}", stats.fps))
            .replace("{p95}", &format!("{:.2}", stats.p95_ms))
            .replace("{pace}", &format!("{:.2}", stats.realtime));
        let target = self.tuning.target();
        if meets_target(stats.p95_ms, stats.realtime, target) {
            text.push('\n');
            text.push_str(
                &Id::Cadence
                    .caption(true)
                    .replace("{target}", &target.to_string()),
            );
        }
        Some(text)
    }

    pub(super) fn optimize_launch(&mut self, c: &Catalog) {
        if self.hardware.optimized && self.screen == Screen::Running && self.can_measure(c) {
            self.begin_trial(true, self.point);
            self.request_estimate(c);
        }
    }

    fn begin_trial(&mut self, launch: bool, original_point: usize) {
        self.tuning.failed = false;
        self.tuning.trial = Some(Trial {
            launch,
            original_point,
            saved_mode: None,
            cancelled: false,
            report: Report {
                scene: Workload::current(self),
                size: UVec2::ZERO,
                rows: vec![],
            },
            phase: Phase::Loading(Instant::now()),
        });
        if self.hardware.optimized {
            self.hardware.calibrate();
        }
        self.screen = Screen::Preparing;
    }

    fn finish_trial(&mut self, trial: Trial, window: &mut Window, success: bool) {
        if let Some(mode) = trial.saved_mode {
            window.present_mode = mode;
        }
        self.overlay.preferences.preview(None);
        self.tuning.failed = !success && !trial.cancelled;
        if trial.launch {
            if success {
                self.screen = Screen::Running;
                return;
            }
            self.hardware.cancel_plan();
        }
        if success {
            self.tuning.report = Some(trial.report);
        }
        self.overlay.leave();
        self.formation = None;
        self.point = trial.original_point;
        self.screen = if trial.launch && trial.cancelled {
            Screen::Menu
        } else {
            Screen::Tuning
        };
    }

    fn advance(&mut self, window: &mut Window, runtime: &Runtime, loaded: bool) -> bool {
        let Some(mut trial) = self.tuning.trial.take() else {
            return false;
        };
        if trial.launch {
            if self.hardware.busy() && !trial.cancelled {
                self.tuning.trial = Some(trial);
                return false;
            }
            let calibrated = !trial.cancelled && !self.hardware.needs_measurement();
            self.finish_trial(trial, window, calibrated);
            return true;
        }
        let size = window.physical_size();
        if trial.saved_mode.is_none() {
            trial.saved_mode = Some(window.present_mode);
            trial.report.size = size;
        }
        let now = Instant::now();
        let loading = match trial.phase {
            Phase::Loading(t) => Some(now - t),
            _ => None,
        };
        if trial.cancelled
            || size != trial.report.size
            || runtime.failed()
            || loading.is_some_and(|age| age > Duration::from_secs(180))
        {
            self.finish_trial(trial, window, false);
            return true;
        }
        let changed = if self.screen == Screen::Preparing {
            if self.hardware.busy() || loading.is_some_and(|age| age.as_secs_f64() < H.transition) {
                self.tuning.trial = Some(trial);
                return false;
            }
            if trial.report.rows.len() == Id::Quality.widget().choices.len() {
                self.finish_trial(trial, window, true);
                return true;
            }
            window.present_mode = PresentMode::AutoNoVsync;
            self.overlay.preferences.preview(Some(trial.choice()));
            self.screen = Screen::Running;
            true
        } else if loading.is_some() && !loaded {
            false
        } else {
            let previous = trial.report.rows.len();
            let changed = trial.sample(now, runtime.time);
            if trial.report.rows.len() != previous {
                // Return through the launch boundary to replay the same initial
                // placement, solver state and camera for every graphics preset.
                self.screen = Screen::Preparing;
            }
            changed
        };
        self.tuning.trial = Some(trial);
        changed
    }
}

pub(super) fn progress(
    mut p: ResMut<Picker>,
    mut window: Single<&mut Window>,
    live: Res<Runtime>,
    server: Res<AssetServer>,
    roots: Query<(&WorldAssetRoot, Has<Children>)>,
) {
    let Some(trial) = p.tuning.trial.as_ref() else {
        if p.tuning
            .report
            .as_ref()
            .is_some_and(|r| r.size != window.physical_size())
        {
            p.tuning.report = None;
        }
        return;
    };
    let loading = p.screen == Screen::Running && matches!(trial.phase, Phase::Loading(_));
    let loaded = !loading
        || (!roots.is_empty()
            && roots
                .iter()
                .all(|(root, spawned)| spawned && server.is_loaded_with_dependencies(root.0.id())));
    if p.bypass_change_detection()
        .advance(&mut window, &live, loaded)
    {
        p.set_changed();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn row(quality: &str, p95_ms: f64, realtime: f64) -> ResultRow {
        let choice = Id::Quality
            .widget()
            .choices
            .iter()
            .find(|q| q.value == quality)
            .unwrap();
        ResultRow {
            choice,
            stats: Cadence {
                fps: 1000. / p95_ms,
                realtime,
                p95_ms,
                frames: 100,
            },
        }
    }

    #[test]
    fn recommendations_need_a_measured_scene_and_live_physics() {
        let mut picker = Picker::default();
        assert!(!picker.hardware.optimized);
        assert!(picker.scene_report().is_none());
        assert_eq!(picker.tuning.target(), H.target_hz);
        assert!(picker.recommendation().is_none());
        picker.tuning.report = Some(Report {
            scene: Workload::current(&picker),
            size: UVec2::new(1280, 720),
            rows: vec![
                row("high", 28., 1.),
                row("balanced", 12., 1.),
                row("low", 6., 0.7),
            ],
        });
        for (hz, expected) in [(30, Some("high")), (60, Some("balanced")), (120, None)] {
            picker.tuning.target = Some(hz);
            assert_eq!(picker.recommendation().map(|q| q.value), expected);
        }
        picker.tuning.target = Some(60);
        picker.overlay.preferences.select(Id::Quality, "balanced");
        let caption = picker.scene_report().unwrap();
        assert!(caption.contains("12.00") && caption.contains("60") && !caption.contains('{'));
        picker.world += 1;
        assert!(picker.recommendation().is_none());
        assert!(picker.scene_report().is_none());
    }

    #[test]
    fn cancelling_restores_swapchain_and_does_not_save_the_test_preset() {
        let mut picker = Picker::default();
        let mut window = Window::default();
        let original = window.present_mode;
        let prefs = toml::to_string(&picker.overlay.preferences).unwrap();
        picker.begin_trial(false, 0);
        picker.hardware = Default::default();
        let trial = picker.tuning.trial.as_mut().unwrap();
        trial.phase = Phase::Loading(Instant::now() - Duration::from_secs(10));
        assert!(picker.advance(&mut window, &Runtime::default(), true));
        assert_eq!(window.present_mode, PresentMode::AutoNoVsync);
        assert_eq!(picker.overlay.preferences.value(Id::Quality), "high");
        assert_eq!(toml::to_string(&picker.overlay.preferences).unwrap(), prefs);
        picker.tuning.trial.as_mut().unwrap().cancelled = true;
        assert!(picker.advance(&mut window, &Runtime::default(), true));
        assert_eq!(window.present_mode, original);
        assert!(!picker.tuning.active());
        assert_eq!(picker.overlay.preferences.value(Id::Quality), "balanced");
        assert!(picker.screen == Screen::Tuning);
    }

    #[test]
    fn scene_assets_must_be_ready_before_warmup_begins() {
        let mut picker = Picker::default();
        let mut window = Window::default();
        picker.begin_trial(false, 0);
        picker.screen = Screen::Running;
        let mut runtime = Runtime::default();
        runtime.time = 1.;
        assert!(!picker.advance(&mut window, &runtime, false));
        assert!(picker.advance(&mut window, &runtime, true));
        assert!(matches!(
            picker.tuning.trial.unwrap().phase,
            Phase::Warming(_)
        ));
    }

    #[test]
    fn measurement_begins_only_after_the_solver_advances_and_warms_up() {
        let mut picker = Picker::default();
        picker.begin_trial(false, 0);
        let trial = picker.tuning.trial.as_mut().unwrap();
        let start = Instant::now();
        assert!(!trial.sample(start, 0.));
        assert!(trial.sample(start, 0.02));
        let ready = start + Duration::from_secs_f64(H.warmup);
        assert!(trial.sample(ready, H.warmup));
        for i in 1..=500 {
            let elapsed = Duration::from_secs_f64(H.duration * f64::from(i) / 500.);
            trial.sample(ready + elapsed, H.warmup + elapsed.as_secs_f64());
        }
        assert_eq!(trial.report.rows.len(), 1);
        let sample = &trial.report.rows[0];
        assert_eq!(sample.choice.value, "high");
        assert_eq!(sample.stats.frames, 500);
        assert!((sample.stats.realtime - 1.).abs() < 1e-6);
        assert_eq!(trial.choice().value, "balanced");
    }
}
