//! A read-only street clock. Only committed simulation frames can advance traffic.
use super::{Catalog, Picker, Screen};
use crate::launch::live::Runtime;
use bevy::prelude::*;
use rumoca_lab_bevy::{
    Result,
    earth::EarthView,
    multiplayer::street::{Publisher, Subscriber},
};
use serde::{Deserialize, Serialize};
use std::{net::SocketAddr, time::Instant};

mod check;
#[cfg(test)]
mod tests;
pub(in crate::launch) use check::check;

camera!(
    street_clock,
    f64,
    [firstSeconds, lastSeconds, firstSun, lastSun, elapsed],
    [seconds, sunUp, period]
);
camera!(
    street_admission,
    f64,
    [
        priorGeneration,
        priorTick,
        priorSeconds,
        generation,
        tick,
        seconds
    ],
    [accept, snap]
);

const RULES: &str = include_str!(concat!(
    env!("OUT_DIR"),
    "/crates/rumoca-lab-bevy/src/street-rules.txt"
));
const MAX_SAFE: u64 = (1 << 53) - 1;

#[derive(Debug, Deserialize, Serialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct Packet {
    version: u8,
    terrain_id: String,
    rules: String,
    generation: u64,
    tick: u64,
    seconds: f64,
    sun_up: f64,
}

impl Packet {
    fn valid(&self, terrain: &str) -> bool {
        self.version == 1
            && self.terrain_id == terrain
            && self.rules == RULES
            && (1..=MAX_SAFE).contains(&self.generation)
            && (1..=MAX_SAFE).contains(&self.tick)
            && (0.0..=1e9).contains(&self.seconds)
            && (-1.0..=1.0).contains(&self.sun_up)
    }

    fn value(&self) -> (f64, f64) {
        (self.seconds, self.sun_up)
    }
}

#[derive(Default)]
struct Timeline {
    accepted: Option<Packet>,
    // Invalidation hides the actor group but retains the high-water mark.
    interval: Option<(Instant, (f64, f64))>,
}

impl Timeline {
    fn push(&mut self, packet: Packet, now: Instant) {
        let previous = self.accepted.as_ref();
        let admission = street_admission::project(
            previous.map_or(0, |p| p.generation) as f64,
            previous.map_or(0, |p| p.tick) as f64,
            previous.map_or(0., |p| p.seconds),
            packet.generation as f64,
            packet.tick as f64,
            packet.seconds,
        );
        if admission.accept == 0. {
            return;
        }
        let first = match previous {
            Some(prior) if admission.snap == 0. && self.interval.is_some() => prior.value(),
            _ => packet.value(),
        };
        self.interval = Some((now, first));
        self.accepted = Some(packet);
    }

    fn sample(&self, now: Instant) -> Option<(f64, f64)> {
        let (arrival, (seconds, sun)) = self.interval?;
        let last = self.accepted.as_ref()?;
        let out = street_clock::project(
            seconds,
            last.seconds,
            sun,
            last.sun_up,
            now.duration_since(arrival).as_secs_f64(),
        );
        Some((out.seconds, out.sunUp))
    }
}

struct Host {
    publisher: Publisher,
    epoch: Option<Instant>,
    generation: u64,
    period: f64,
}

impl Host {
    fn bind(address: SocketAddr) -> Result<Self> {
        Ok(Self {
            publisher: Publisher::bind(address)?,
            epoch: None,
            generation: 0,
            period: street_clock::project(0., 0., 0., 0., 0.).period,
        })
    }

    fn update(
        &mut self,
        line: &mut Timeline,
        terrain: &str,
        commit: Option<(Instant, f64)>,
        sun: f64,
        now: Instant,
    ) {
        let Some((epoch, seconds)) = commit else {
            if self.epoch.take().is_some() {
                line.interval = None;
                self.publisher.send(None);
            }
            return;
        };
        let mut tick = 1;
        if self.epoch == Some(epoch)
            && let Some(last) = &line.accepted
            && seconds >= last.seconds
        {
            if last.value() == (seconds, sun)
                || line
                    .interval
                    .is_some_and(|(at, _)| now.duration_since(at).as_secs_f64() < self.period)
            {
                return;
            }
            tick = last.tick + 1;
        } else {
            self.generation += 1;
            self.epoch = Some(epoch);
        }
        let packet = Packet {
            version: 1,
            terrain_id: terrain.into(),
            rules: RULES.into(),
            generation: self.generation,
            tick,
            seconds,
            sun_up: sun,
        };
        if !packet.valid(terrain) {
            self.epoch = None;
            line.interval = None;
            self.publisher.send(None);
            return;
        }
        self.publisher.send(Some(
            serde_json::to_string(&packet).expect("finite street packet"),
        ));
        line.push(packet, now);
    }
}

struct Client {
    subscriber: Subscriber,
    connection: u64,
    text: Option<String>,
    rejected: bool,
}

impl Client {
    fn update(&mut self, line: &mut Timeline, terrain: &str, now: Instant) {
        let (connection, result) = self.subscriber.latest_with_connection();
        if self.connection != connection {
            self.connection = connection;
            self.text = None;
            self.rejected = false;
            *line = Timeline::default();
        }
        let Ok(Some(text)) = result else {
            self.text = None;
            line.interval = None;
            return;
        };
        if self.rejected || self.text.as_ref() == Some(&text) {
            return;
        }
        match serde_json::from_str::<Packet>(&text) {
            Ok(packet) if packet.valid(terrain) => {
                if line
                    .accepted
                    .as_ref()
                    .is_none_or(|p| packet.generation > p.generation)
                {
                    info!(
                        "Joined street traffic generation {} at tick {}",
                        packet.generation, packet.tick
                    );
                }
                line.push(packet, now);
            }
            _ => {
                warn!("Invalid street clock or different terrain snapshot or street rules");
                self.rejected = true;
                line.interval = None;
            }
        }
        self.text = Some(text);
    }
}

enum Mode {
    Solo,
    Publish(Host),
    Follow(Client),
}

#[derive(Resource)]
pub(in crate::launch) struct Clock {
    mode: Mode,
    world: usize,
    terrain: String,
    line: Timeline,
    pub(super) sample: Option<(f64, f64)>,
}

impl Clock {
    pub(in crate::launch) fn open(
        host: Option<SocketAddr>,
        follow: Option<&str>,
        catalog: &Catalog,
        world: usize,
    ) -> Result<Self> {
        let mut clock = Self {
            mode: Mode::Solo,
            world,
            terrain: String::new(),
            line: default(),
            sample: None,
        };
        if host.is_none() && follow.is_none() {
            return Ok(clock);
        }
        let survey = &catalog.worlds[world];
        clock.terrain = survey
            .preview
            .terrain_id
            .clone()
            .filter(|_| {
                survey
                    .activity
                    .as_ref()
                    .is_some_and(super::Activity::shareable)
            })
            .ok_or("A traffic clock requires a verified survey with active routes")?;
        clock.mode = if let Some(addr) = host {
            let host = Host::bind(addr)?;
            println!(
                "Survey traffic clock listening at ws://{}/traffic",
                host.publisher.address()
            );
            Mode::Publish(host)
        } else {
            Mode::Follow(Client {
                subscriber: Subscriber::connect(follow.unwrap())?,
                connection: 0,
                text: None,
                rejected: false,
            })
        };
        Ok(clock)
    }
}

pub(in crate::launch) fn sync(
    picker: Res<Picker>,
    live: Res<Runtime>,
    earth: Res<EarthView>,
    mut clock: ResMut<Clock>,
) {
    let now = Instant::now();
    let clock = &mut *clock;
    let selected = picker.world == clock.world && picker.screen == Screen::Running;
    let light = earth.frame[1];
    let sun = if light.w > 0. {
        f64::from(light.z).clamp(-1., 1.)
    } else {
        1.
    };
    match &mut clock.mode {
        Mode::Solo => (),
        Mode::Publish(host) => {
            let frame = if selected { live.street_commit() } else { None };
            host.update(&mut clock.line, &clock.terrain, frame, sun, now);
        }
        Mode::Follow(client) => client.update(&mut clock.line, &clock.terrain, now),
    }
    clock.sample = if !selected || matches!(clock.mode, Mode::Solo) {
        Some((live.time, sun))
    } else {
        clock.line.sample(now)
    };
}
