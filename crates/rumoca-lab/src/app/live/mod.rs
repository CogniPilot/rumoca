//! Display and input for prepared Modelica sessions. Hosts exchange commands and completed samples.
mod feed;
mod instruments;
mod map;
mod pack;
mod panels;
mod widgets;

#[cfg(not(target_arch = "wasm32"))]
mod native;
#[cfg(target_arch = "wasm32")]
mod web;

#[cfg(not(target_arch = "wasm32"))]
use native as platform;
#[cfg(target_arch = "wasm32")]
use web as platform;

pub(super) use pack::Selection;
use super::{Display, description::{DIALOG, Theme}};
use crate::actions::Id;
use feed::{Command, Controls, Frame, Inbox};
use instruments::Meter;
use pack::{Catalog, Entry};
use platform::{Connection, Source};
use std::{collections::{BTreeMap, BTreeSet}, sync::Arc};
use winit::event::WindowEvent;

pub(super) struct Session {
    catalog: Arc<Catalog>,
    source: Source,
    index: usize,
    connection: Connection,
    inbox: Inbox,
    frame: Frame,
    controls: Controls,
    detail: String,
    motors: String,
    state: String,
    failed: bool,
    held: BTreeMap<String, BTreeSet<String>>,
    speed: &'static str,
    paused: bool,
    collapsed: bool,
    telemetry: bool,
    show_position: bool,
    show_motors: bool,
    panel: Option<Id>,
    chart: map::Chart,
    pub meter: Meter,
}

impl Session {
    fn start(catalog: Arc<Catalog>, source: Source, index: usize) -> Result<Self, String> {
        let inbox = Inbox::default();
        let connection = source.connect(catalog.clone(), index, inbox.clone())?;
        Ok(Self {
            catalog, source, index, connection, inbox,
            frame: Frame::default(),
            controls: Controls::default(),
            detail: String::new(), motors: String::new(), state: crate::actions::LOADING.into(), failed: false,
            held: BTreeMap::new(), speed: Id::Speed.widget().initial_value,
            paused: false, collapsed: false, telemetry: true, panel: None,
            show_position: Id::TelemetryPosition.widget().initial_value == "true",
            show_motors: Id::TelemetryMotors.widget().initial_value == "true",
            chart: map::Chart::default(), meter: Meter::default(),
        })
    }

    fn placement(&self) -> &Entry {
        &self.catalog.placements[self.index]
    }

    fn switch(&mut self, index: usize) {
        match Self::start(self.catalog.clone(), self.source.clone(), index) {
            Ok(mut next) => {
                next.paused = self.paused;
                next.speed = self.speed;
                next.telemetry = self.telemetry;
                next.show_position = self.show_position;
                next.show_motors = self.show_motors;
                *self = next;
            }
            Err(e) => self.state = e,
        }
    }

    fn update(&mut self) {
        let pending = self.inbox.read();
        for (file, bytes) in pending.charts { self.chart.load(file, bytes); }
        if let Some(phase) = pending.phase { self.state = phase; }
        if let Some(frame) = pending.frame { self.frame = frame; }
        if let Some(detail) = pending.detail { self.detail = detail; }
        if let Some(motors) = pending.motors { self.motors = motors; }
        if let Some(controls) = pending.controls {
            self.controls = controls;
            self.state.clear();
            self.send_speed();
        }
        if let Some(error) = pending.error {
            self.failed = true;
            self.state = error;
        }
        self.meter.observe(self.frame.time, pending.samples);
    }

    fn send_speed(&self) {
        let speed = if self.paused { 0. } else { self.speed.parse().unwrap_or(1.) };
        self.connection.send(Command::Speed { speed });
    }

    fn pause(&mut self) {
        self.paused = !self.paused;
        self.blur();
        self.send_speed();
        self.meter.restart();
    }

    fn reset(&mut self) {
        self.blur();
        if self.failed { self.switch(self.index); }
        else { self.connection.send(Command::Reset { reset: true }); }
        self.meter.restart();
    }

    fn blur(&mut self) {
        self.held.clear();
        self.connection.send(Command::Blur { blur: true });
    }

    fn press(&mut self, source: &str, code: &str, down: bool) {
        let owners = self.held.entry(code.to_owned()).or_default();
        let was_up = owners.is_empty();
        if down { owners.insert(source.to_owned()); } else { owners.remove(source); }
        if was_up != owners.is_empty() {
            self.connection.send(Command::Key { code: code.to_owned(), down: !owners.is_empty() });
        }
        if owners.is_empty() { self.held.remove(code); }
    }

    pub fn input(&mut self, event: &WindowEvent, modal: bool) {
        if matches!(event, WindowEvent::Focused(false)) {
            self.blur();
            return;
        }
        let WindowEvent::KeyboardInput { event, .. } = event else { return };
        if event.repeat || modal { return; }
        let winit::keyboard::PhysicalKey::Code(code) = event.physical_key else { return };
        let key = format!("{code:?}");
        let down = event.state.is_pressed();
        match Id::key_binding(&key) {
            Some(Id::Pause) if down => self.pause(),
            Some(Id::Respawn) if down => self.reset(),
            Some(Id::Controls) if down => self.toggle(Id::Controls),
            Some(Id::MainMenu) if down => {
                self.blur();
                self.panel = if self.panel.is_some() { None } else { Some(Id::Menu) };
            }
            _ if self.controls.keys.contains(&key) || matches!(key.as_str(), "ShiftLeft" | "ShiftRight") => {
                self.press("keyboard", &key, down);
            }
            _ => (),
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
pub(super) fn native(mut args: Selection) -> super::Result<Option<Session>> {
    let Some(path) = args.sessions.take() else { return Ok(None); };
    let source = Source(path);
    let catalog = source.catalog()?;
    let index = catalog.select(&args)?;
    Ok(Some(Session::start(Arc::new(catalog), source, index)?))
}

#[cfg(target_arch = "wasm32")]
pub(super) async fn web(args: &web_sys::UrlSearchParams) -> Result<Option<Session>, String> {
    if !args.has("session") { return Ok(None); }
    let selection = Selection {
        world: args.get("world"), entity: args.get("entity"), spawn: args.get("spawn"),
    };
    let catalog = platform::catalog().await?;
    let index = catalog.select(&selection)?;
    Ok(Some(Session::start(Arc::new(catalog), Source, index)?))
}
