//! On-demand desktop calibration. The simulation never waits for a GPU fence.
mod compute;
mod inventory;
mod plan;
pub(super) use plan::Watch;
mod profile;

use super::{
    Action, Catalog, Picker,
    ground_lights::{gpu::Probe, survey},
    menu::HARDWARE,
    ui::*,
};
use bevy::{
    prelude::*,
    render::{
        RenderApp, RenderStartup,
        renderer::{RenderAdapter, RenderDevice, RenderInstance, RenderQueue},
    },
};
use inventory::{Graphics, Inventory};
use profile::{Profile, Run};
use std::{
    fs, io,
    path::PathBuf,
    sync::{Arc, OnceLock},
    thread,
};

#[derive(Clone, Copy)]
pub(super) enum Command {
    Mode(bool),
    Retry,
    Recalibrate,
    Export,
    Reset,
    Page(isize),
    Overview,
}

#[derive(Default)]
pub(super) struct Setup {
    pub(super) optimized: bool,
    machine: Inventory,
    key: String,
    profile: Option<Profile>,
    forecast: plan::Forecast,
    validate: bool,
    validation_only: bool,
    exported: Option<PathBuf>,
    requested: bool,
    discover: bool,
    measuring: bool,
    failed: bool,
    unsaved: bool,
    page: Option<usize>,
}

fn location() -> Option<PathBuf> {
    Some(dirs::config_dir()?.join("rumoca").join("hardware.toml"))
}

impl Setup {
    fn update(&mut self, profile: Option<Profile>) {
        if profile.is_none() {
            self.forecast = plan::Forecast::default();
        }
        self.exported = None;
        self.machine.measurements(profile.as_ref());
        if let Some(rows) = self.forecast.details() {
            self.machine.evaluation(rows);
        }
        self.page = None;
        self.profile = profile;
    }

    pub(super) fn image(
        &self,
        source: &super::prepared::Manifest,
    ) -> Option<&super::prepared::Image> {
        self.optimized
            .then(|| self.forecast.image(source))
            .flatten()
    }

    pub(super) fn watch(&self, source: &super::prepared::Manifest) -> Option<Watch> {
        self.optimized
            .then(|| self.forecast.watch(source))
            .flatten()
    }

    pub(super) fn warning(&self) -> bool {
        self.optimized && !self.busy() && self.forecast.differences()
    }

    pub(super) fn plan(&self) -> Option<String> {
        if !self.optimized {
            return None;
        }
        if self.measuring || self.requested {
            return Some(HARDWARE.calibration.into());
        }
        if self.forecast.busy() {
            return Some(HARDWARE.planning.into());
        }
        self.forecast.summary()
    }

    pub(super) fn cancel_plan(&mut self) {
        self.forecast = plan::Forecast::default();
    }

    pub(super) fn busy(&self) -> bool {
        self.measuring || self.requested || self.forecast.busy()
    }

    pub(super) fn needs_measurement(&self) -> bool {
        self.profile.is_none()
    }

    pub(super) fn open(&mut self) {
        self.page = None;
        self.discover = !self.measuring;
        if !self.measuring && self.profile.as_ref().is_none_or(|p| p.validation.is_none()) {
            self.requested = true;
            self.validate = true;
            self.validation_only = self.profile.is_some();
        }
    }

    pub(super) fn calibrate(&mut self) {
        if !self.busy() && self.needs_measurement() {
            self.requested = true;
            self.validate = false;
        }
    }

    pub(super) fn apply(&mut self, command: Command) {
        match command {
            Command::Mode(optimized) => self.optimized = optimized,
            Command::Recalibrate if self.warning() => {
                self.requested = true;
                self.validate = false;
                self.validation_only = false;
                self.forecast.reprice();
            }
            Command::Retry if !self.measuring => {
                self.requested = true;
                self.validate = true;
                self.validation_only = false;
                self.cancel_plan();
            }
            Command::Export if let Some(profile) = &self.profile => {
                self.exported = location()
                    .map(|p| p.with_extension("json"))
                    .filter(|file| profile.export(file, &self.machine).is_ok());
                self.unsaved = self.exported.is_none();
            }
            Command::Reset if !self.measuring => {
                self.requested = false;
                self.update(None);
                self.failed = false;
                self.unsaved = location().is_none_or(|file| {
                    fs::remove_file(file).is_err_and(|e| e.kind() != io::ErrorKind::NotFound)
                });
            }
            Command::Page(by) => {
                let count = self.machine.pages.len();
                if count > 0 {
                    self.page = Some(
                        (self.page.unwrap_or(0) as isize + by).rem_euclid(count as isize) as usize,
                    );
                }
            }
            Command::Overview => self.page = None,
            _ => {}
        }
    }

    fn complete(&mut self, profile: Option<Profile>) {
        self.measuring = false;
        self.failed = profile.is_none();
        if let Some(p) = profile {
            self.unsaved = location().is_none_or(|file| p.save(&file).is_err());
            self.update(Some(p));
        }
    }
}

fn identify(mut picker: ResMut<Picker>, adapter: Option<Res<RenderAdapter>>) {
    let setup = &mut picker.hardware;
    setup.machine = Inventory::identify(adapter.as_deref());
    setup.key = setup.machine.key();
    setup.update(location().and_then(|file| Profile::load(&file, &setup.key)));
}

#[derive(Resource, Default, Clone)]
struct Instance(Arc<OnceLock<RenderInstance>>);
type Report = (Vec<Graphics>, Option<Profile>);

fn progress(
    mut picker: ResMut<Picker>,
    catalog: Res<Catalog>,
    device: Option<Res<RenderDevice>>,
    queue: Option<Res<RenderQueue>>,
    instance: Res<Instance>,
    mut worker: Local<Option<thread::JoinHandle<Report>>>,
) {
    if let Some(job) = worker.as_ref() {
        if job.is_finished() {
            let (others, profile) = worker
                .take()
                .and_then(|w| w.join().ok())
                .unwrap_or_default();
            picker.hardware.machine.extend(others);
            if picker.hardware.measuring {
                picker.hardware.complete(profile);
            }
        }
        return;
    }
    if !picker.hardware.requested && !picker.hardware.discover {
        if picker.bypass_change_detection().hardware.forecast.changed() {
            let setup = &mut picker.hardware;
            if let Some(rows) = setup.forecast.details() {
                setup.machine.measurements(setup.profile.as_ref());
                setup.machine.evaluation(rows);
                setup.page = None;
            }
        }
        if picker.hardware.forecast.busy() {
            let setup = &mut picker.bypass_change_detection().hardware;
            if let Some(rows) = setup.forecast.poll(&catalog.host, setup.profile.as_ref()) {
                setup.machine.measurements(setup.profile.as_ref());
                setup.machine.evaluation(rows);
                setup.page = None;
            }
            if !setup.forecast.busy() {
                picker.set_changed();
            }
        }
        return;
    }
    let setup = &mut picker.hardware;
    setup.discover = false;
    setup.measuring = std::mem::take(&mut setup.requested);
    let measure = setup.measuring;
    if measure {
        setup.failed = false;
    }
    let data = (measure && setup.validate)
        .then(|| survey(&catalog, HARDWARE.source))
        .flatten();
    let existing = if std::mem::take(&mut setup.validation_only) {
        setup.profile.clone()
    } else {
        None
    };
    let render = device.zip(queue).map(|(d, q)| (d.clone(), q.clone()));
    let key = setup.key.clone();
    let instance = instance.0.get().cloned();
    *worker = thread::Builder::new()
        .name("hardware-calibration".into())
        .spawn(move || {
            let others = instance
                .as_ref()
                .map(inventory::enumerate)
                .unwrap_or_default();
            let profile = measure.then(|| match existing {
                Some(mut cached) => {
                    cached.validation = data
                        .as_deref()
                        .and_then(|bytes| profile::validate(render, bytes));
                    cached
                }
                None => profile::measure(key, render, data.as_deref()),
            });
            (others, profile)
        })
        .ok();
    if worker.is_none() && setup.measuring {
        setup.complete(None);
    }
}

pub(super) fn register(app: &mut App) {
    let bridge = Instance::default();
    if let Some(render) = app.get_sub_app_mut(RenderApp) {
        let shared = bridge.clone();
        render.add_systems(RenderStartup, move |instance: Res<RenderInstance>| {
            let _ = shared.0.set(instance.clone());
        });
    }
    app.insert_resource(bridge)
        .add_systems(Startup, identify)
        .add_systems(Update, progress.before(super::ui::refresh));
}

fn metric(ms: f64) -> String {
    if ms < 0. || !ms.is_finite() {
        return HARDWARE.unavailable.to_owned();
    }
    format!("{ms:.3} {}", HARDWARE.units)
}

pub(super) fn cells<const N: usize>(
    parent: &mut ChildSpawnerCommands,
    columns: [&str; N],
    color: Color,
) {
    parent.spawn(row()).with_children(|r| {
        for text in columns {
            r.spawn(Node {
                flex_grow: 1.,
                flex_basis: px(0),
                ..default()
            })
            .with_child(label(text, 14., color));
        }
    });
}

fn result(p: &mut ChildSpawnerCommands, lighting: &str, run: &Run) {
    let h = &HARDWARE;
    for (name, device, sample) in [(lighting, h.processor, run.cpu), ("", h.graphics, run.gpu)] {
        cells(
            p,
            [
                name,
                device,
                &metric(sample.host_ms),
                &metric(sample.ready_ms),
            ],
            TEXT,
        );
    }
}

impl Setup {
    fn status(&self) -> &'static str {
        let h = &HARDWARE;
        if self.measuring || self.requested {
            h.measuring
        } else if self.failed {
            h.failed
        } else if self.unsaved {
            h.unsaved
        } else if self.profile.is_some() {
            h.saved
        } else {
            h.automatic
        }
    }

    fn details(&self, p: &mut ChildSpawnerCommands, index: usize) {
        let h = &HARDWARE;
        let page = &self.machine.pages[index];
        p.spawn(label(
            format!(
                "{}    {}/{}",
                h.details,
                index + 1,
                self.machine.pages.len()
            ),
            27.,
            TEXT,
        ));
        p.spawn(label(&page.title, 18., MINT));
        p.spawn((
            Node {
                min_height: px(300),
                padding: UiRect::all(px(12)),
                ..default()
            },
            BackgroundColor(BASE),
        ))
        .with_child(label(&page.content, 14., TEXT));
        p.spawn(row()).with_children(|r| {
            button(
                r,
                h.previous,
                Action::Hardware(Command::Page(-1)),
                FIELD,
                TEXT,
                42.,
            );
            button(
                r,
                h.next,
                Action::Hardware(Command::Page(1)),
                FIELD,
                TEXT,
                42.,
            );
            button(
                r,
                h.close,
                Action::Hardware(Command::Overview),
                MINT,
                BASE,
                42.,
            );
        });
    }

    pub(super) fn render(&self, p: &mut ChildSpawnerCommands) {
        if let Some(index) = self.page {
            self.details(p, index);
            return;
        }
        let ready = self.profile.is_some() && !self.busy();
        self.hardware_info(p, ready);
        self.controls(p, ready);
    }

    fn hardware_info(&self, p: &mut ChildSpawnerCommands, ready: bool) {
        let h = &HARDWARE;
        let m = &self.machine;
        p.spawn(label(
            if ready {
                h.ready
            } else if self.busy() {
                h.measurements
            } else {
                h.title
            },
            30.,
            TEXT,
        ));
        p.spawn(label(if ready { h.ready_tip } else { h.intro }, 15., MUTED));
        let gpu = m.active.as_deref().unwrap_or(h.unavailable);
        let device = format!(
            "{}   {}\n{}   {}\n{}\n{}   {}\n{}   {}",
            h.system,
            m.system,
            h.cpu,
            m.cpu,
            m.topology,
            h.gpu,
            gpu,
            h.adapters,
            m.graphics.len()
        );
        p.spawn(label(device, 15., TEXT));
        if let Some(profile) = &self.profile {
            p.spawn(label(
                format!(
                    "{} · {} · {} {}  ·  {} {}",
                    h.workloads,
                    h.measured_count,
                    h.processor,
                    profile.processor.len(),
                    h.graphics,
                    profile.device.len()
                ),
                15.,
                MINT,
            ));
        }
        if let Some(validation) = self.profile.as_ref().and_then(|p| p.validation.as_ref()) {
            p.spawn(label(
                format!("{} · {} · {}", h.validation, h.held_out, h.timings),
                19.,
                TEXT,
            ));
            p.spawn(label(h.note, 14., MUTED));
            p.spawn((
                Node {
                    width: percent(100),
                    flex_direction: FlexDirection::Column,
                    row_gap: px(7),
                    padding: UiRect::all(px(12)),
                    border_radius: BorderRadius::all(px(8)),
                    ..default()
                },
                BackgroundColor(BASE),
            ))
            .with_children(|panel| {
                cells(panel, [h.lighting, h.device, h.host, h.total], MUTED);
                result(panel, h.day, &validation.day);
                result(panel, h.night, &validation.night);
            });
        }
    }

    fn controls(&self, p: &mut ChildSpawnerCommands, ready: bool) {
        let h = &HARDWARE;
        let status = if self.profile.is_some() && !self.failed && !self.measuring {
            format!("{}   ·   {}", h.measured, self.status())
        } else {
            self.status().to_owned()
        };
        p.spawn(label(status, 15., MINT));
        if let Some(file) = &self.exported {
            p.spawn(label(
                format!("{} · {}", h.exported, file.display()),
                14.,
                MINT,
            ));
        }
        if !self.busy() {
            p.spawn(row()).with_children(|r| {
                button(
                    r,
                    h.test_scene,
                    Action::Open(super::Screen::Tuning),
                    FIELD,
                    MINT,
                    38.,
                );
                if ready {
                    button(
                        r,
                        h.export_profile,
                        Action::Hardware(Command::Export),
                        FIELD,
                        TEXT,
                        38.,
                    );
                }
            });
        }
        p.spawn(row()).with_children(|r| {
            button(
                r,
                h.details,
                Action::Hardware(Command::Page(0)),
                FIELD,
                TEXT,
                39.,
            );
            if !self.measuring {
                button(
                    r,
                    h.retry,
                    Action::Hardware(Command::Retry),
                    FIELD,
                    TEXT,
                    39.,
                );
                if self.profile.is_some() {
                    button(
                        r,
                        h.reset,
                        Action::Hardware(Command::Reset),
                        FIELD,
                        TEXT,
                        39.,
                    );
                }
            }
            button(r, h.close, Action::Back, MINT, BASE, 39.);
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use profile::Sample;

    #[test]
    fn validation_results_never_choose_the_execution_device() {
        let fast = Sample::from(Some([0.2, 0.3]));
        let slow = Sample::from(Some([1.0, 1.2]));
        let mut setup = Setup::default();
        setup.calibrate();
        assert!(setup.requested && !setup.validate);
        setup.requested = false;
        setup.update(Some(Profile {
            key: String::new(),
            processor: vec![],
            device: vec![],
            validation: Some(profile::Validation {
                day: Run {
                    cpu: fast,
                    gpu: slow,
                },
                night: Run {
                    cpu: slow,
                    gpu: fast,
                },
            }),
        }));
        assert!(setup.plan().is_none());
        setup.apply(Command::Mode(true));
        assert!(setup.plan().is_none());
        setup.open();
        assert!(setup.discover && !setup.requested);
        setup.apply(Command::Retry);
        assert!(setup.requested);
        setup.update(None);
        assert_eq!(setup.plan().as_deref(), Some(HARDWARE.calibration));
        assert!(setup.forecast.summary().is_none());
    }
}
