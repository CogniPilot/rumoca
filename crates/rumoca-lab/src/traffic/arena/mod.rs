//! Optional arcade match at committed simulation times. All aircraft keep their
//! own flight models. Display cadence, camera selection and labels have no effect.
#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod pilot {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/air_match.rs"));
}
mod contact;
pub use contact::Contact;
mod countermeasures;
mod damage;
#[cfg(any(test, all(feature = "browser", target_arch = "wasm32")))]
mod frame;
mod instruments;
pub use instruments::MatchInstruments;
pub mod particles;
mod pieces;
#[cfg(test)]
mod tests;
use crate::deck::instruments::{CannonFlash, FleetTeam};
use pieces::{Piece, Shot};
use serde::{Deserialize, Serialize};
#[cfg(all(feature = "browser", target_arch = "wasm32"))]
use wasm_bindgen::prelude::*;

pub type Point = [f64; 3];

fn offset(a: Point, b: Point) -> Point {
    std::array::from_fn(|i| a[i] - b[i])
}
fn add(a: Point, b: Point) -> Point {
    std::array::from_fn(|i| a[i] + b[i])
}
fn dot(a: Point, b: Point) -> f64 {
    a[0] * b[0] + a[1] * b[1] + a[2] * b[2]
}
fn unit(a: Point) -> Point {
    let n = dot(a, a).sqrt().max(1e-8);
    a.map(|v| v / n)
}

#[derive(Clone, Copy, Default, Debug, Deserialize)]
pub struct Aircraft {
    pub position: Point,
    /// Local id and the world pose resolved by the parent's ECS Render system.
    #[serde(default)]
    pub carried: [[f64; 8]; 6],
    pub heading: f64,
    pub pitch: f64,
    #[serde(default)]
    pub bank: f64,
    pub height: f64,
    pub crashed: bool,
    pub manual: bool,
    pub missile: bool,
    pub cannon: bool,
    #[serde(default)]
    pub flare: bool,
    #[serde(default)]
    pub chaff: bool,
}

impl Aircraft {
    fn axis(self) -> Point {
        let (s, c) = self.heading.sin_cos();
        [s * self.pitch.cos(), c * self.pitch.cos(), self.pitch.sin()]
    }
    fn valid(self) -> bool {
        self.position
            .into_iter()
            .chain([self.pitch, self.heading, self.bank, self.height])
            .chain(self.carried.into_iter().flatten())
            .all(f64::is_finite)
    }
}

#[derive(Clone, Default, Serialize)]
pub struct Pilot {
    pub team: u8,
    pub health: u8,
    pub components: [u8; 7],
    pub rack: u8,
    pub defense: countermeasures::Defense,
    pub holes: Vec<damage::Mark>,
    /// Selected game marker in the aircraft's forward, left, up frame.
    pub marker: Point,
    pub contacts: Vec<Contact>,
    pub rear_warning: bool,
    pub reference: Point,
    pub target: Option<usize>,
    pub lock: f64,
    pub tone: u8,
    pub missiles: u8,
    pub rounds: u16,
    pub hit: f64,
    pub flash: f64,
    pub phase: &'static str,
    #[serde(skip)]
    gun_phase: f64,
    pub drum: f64,
    pub spin: f64,
    #[serde(skip)]
    last_height: Option<f64>,
    #[serde(skip)]
    disabled_time: f64,
    #[serde(skip)]
    rack_wait: f64,
    #[serde(skip)]
    pressed: bool,
    #[serde(skip)]
    last: Option<Point>,
    #[serde(skip)]
    heading: f64,
    #[serde(skip)]
    manual: bool,
}

#[derive(Clone, Serialize)]
#[cfg_attr(all(feature = "browser", target_arch = "wasm32"), wasm_bindgen)]
pub struct Arena {
    pilots: Vec<Pilot>,
    shots: Vec<Piece>,
    events: Vec<damage::Event>,
    #[serde(skip)]
    event_id: u32,
    elapsed: f64,
    winner: Option<u8>,
    #[serde(skip)]
    serial: u32,
    #[serde(skip)]
    contested: bool,
    #[serde(skip)]
    waiting_for_departure: bool,
    #[serde(skip)]
    armed: bool,
}

impl Arena {
    pub fn new(teams: &[u8], armed: bool) -> Result<Self, String> {
        let plan = super::formation::roster_plan(teams.iter().copied(), armed);
        let unknown = |&team: &u8| FleetTeam::Input { team: team.into() }.project().side < 0.;
        if plan.valid <= 0. || teams.iter().any(unknown) {
            return Err("Expected one to eight blue or red aircraft".into());
        }
        let pilots = teams
            .iter()
            .map(|&team| Pilot {
                team,
                health: 100,
                components: [100; 7],
                rack: if armed { 0x3f } else { 0 },
                defense: countermeasures::Defense::new(armed),
                missiles: if armed { 6 } else { 0 },
                rounds: if armed { 500 } else { 0 },
                phase: "Joining",
                ..Pilot::default()
            })
            .collect();
        Ok(Self {
            pilots,
            shots: Vec::new(),
            events: Vec::new(),
            event_id: 0,
            elapsed: 0.,
            serial: 0,
            winner: None,
            waiting_for_departure: false,
            contested: plan.contested > 0.,
            armed,
        })
    }
    pub fn mounts(&self) -> &'static [Point] {
        if self.armed { &*pieces::MOUNTS } else { &[] }
    }
    pub fn pilots(&self) -> &[Pilot] {
        &self.pilots
    }
    pub fn pieces(&self) -> &[Piece] {
        &self.shots
    }
    pub fn events(&self) -> &[damage::Event] {
        &self.events
    }
    pub fn elapsed(&self) -> f64 {
        self.elapsed
    }
    pub fn armed(&self) -> bool {
        self.armed
    }
    pub fn winner(&self) -> Option<u8> {
        self.winner
    }

    pub fn advance(&mut self, dt: f64, flight: &[Aircraft]) -> Result<(), String> {
        if !(0.0..=0.1).contains(&dt)
            || self.pilots.len() != flight.len()
            || !flight.iter().all(|a| a.valid())
        {
            return Err("Invalid committed aircraft frame".into());
        }
        if self.elapsed == 0. {
            self.waiting_for_departure = flight.iter().any(|p| p.height < 8.);
        }
        if self.waiting_for_departure && flight.iter().all(|p| p.height > 100. || p.crashed) {
            self.waiting_for_departure = false;
        }
        self.elapsed += dt;
        self.events.retain(|e| self.elapsed - e.time <= 5.0);
        for (i, &plane) in flight.iter().enumerate() {
            let pilot = &mut self.pilots[i];
            pilot.heading = plane.heading;
            pilot.manual = plane.manual;
            pilot.contacts.clear();
            for other in flight {
                pilot.contacts.push(plane.contact(other.position)?);
            }
            pilot.hit = (pilot.hit - dt).max(0.);
            pilot.flash = (pilot.flash - dt).max(0.);
            if pilot.health > 0 && pilot.out(&plane, dt) {
                pilot.health = 0;
                let velocity = offset(plane.position, pilot.last.unwrap_or(plane.position))
                    .map(|v| v / dt.max(0.001));
                self.event("out", i, plane.position, velocity, None);
            }
        }
        if self.winner.is_some() {
            // Keep the winning pilots on their normal patrol and the event
            // clock advancing. The result and scores are final.
            self.shots.clear();
            for i in 0..flight.len() {
                let p = &mut self.pilots[i];
                p.defense.incoming = false;
                p.defense.tracked = false;
                p.tone = 0;
                p.last = Some(flight[i].position);
                if p.health > 0 {
                    self.direct(i, flight, 0.)?;
                }
            }
            return Ok(());
        }
        if self.armed && dt > 0. {
            self.respond(dt, flight);
        }
        // Decisions use a common snapshot. Apply simultaneous hits after all launches.
        for i in 0..flight.len() {
            if self.pilots[i].health > 0 {
                self.direct(i, flight, dt)?;
            }
        }
        self.simulate(dt, flight)?;
        let mut alive = [false; 3];
        for (p, a) in self.pilots.iter_mut().zip(flight) {
            p.last = Some(a.position);
            if p.health == 0 {
                p.phase = "Out";
                p.lock = 0.;
                p.tone = 0;
                p.flash = 0.;
                continue;
            }
            alive[p.team as usize] = true;
        }
        if self.contested && !(alive[1] && alive[2]) {
            self.winner = Some(if alive[1] {
                1
            } else if alive[2] {
                2
            } else {
                0
            });
        }
        Ok(())
    }
    fn marker(&self, i: usize) -> Option<usize> {
        let pilot = &self.pilots[i];
        let score = |j: usize| {
            let contact = pilot.contacts[j];
            let keep = if Some(j) == pilot.target { 0.68 } else { 1. };
            let pair = if j % 2 == i % 2 { 0.89 } else { 1. };
            contact.distance * keep * pair / (1.3 + contact.facing * 0.40)
        };
        (0..pilot.contacts.len())
            .filter(|&j| self.pilots[j].health > 0 && self.pilots[j].team != pilot.team)
            .min_by(|&a, &b| score(a).total_cmp(&score(b)))
    }
    fn direct(&mut self, i: usize, flight: &[Aircraft], dt: f64) -> Result<(), String> {
        let plane = flight[i];
        // Give the player a live contact while the other pilots hold their orbit.
        let target = if self.waiting_for_departure && !plane.manual {
            None
        } else {
            self.marker(i)
        };
        let jammed = target.is_some_and(|j| self.pilots[j].defense.masked > 0.);
        let rear_warning = self.armed
            && self.pilots[i]
                .contacts
                .iter()
                .enumerate()
                .any(|(j, other)| {
                    let that = &self.pilots[j];
                    if that.health == 0 || that.team == self.pilots[i].team {
                        return false;
                    }
                    other.distance < 1800. && other.facing < -0.72
                });
        let pilot = &mut self.pilots[i];
        pilot.rear_warning = rear_warning;
        if target != pilot.target {
            pilot.lock = 0.;
            pilot.target = target;
        }
        let patrol = target.is_none();
        let station = if pilot.team == 1 { -950. } else { 3300. };
        let contact = match target {
            Some(j) => pilot.contacts[j],
            None => plane.contact([station, 0., 770. + i as f64 * 80.])?,
        };
        let view = contact.facing;
        pilot.marker = if patrol { [0.; 3] } else { contact.body };
        let input = [
            contact.east.atan2(contact.north) - plane.heading,
            contact.horizontal,
            contact.up,
            plane.height,
            view,
            f64::from(patrol),
            if i % 2 == 0 { 1. } else { -1. },
            self.elapsed + 2.7 * i as f64,
            dt,
            pilot.lock,
            f64::from(
                self.armed && plane.height >= 15. && pilot.missiles > 0 && self.winner.is_none(),
            ),
            f64::from(jammed),
            f64::from(pilot.defense.incoming),
        ];
        let mut outputs = [0.; pilot::Y_LEN];
        pilot::refresh_algebraics(self.elapsed, &mut outputs, &input)
            .map_err(|_| "Invalid game marker")?;
        let get = |name| outputs[pilot::y_slot(name).expect("AirMatchPilot output")];
        pilot.reference = ["bankRef", "pathRef", "speedRef"].map(get);
        pilot.lock = get("progress");
        pilot.tone = get("tone") as u8;
        pilot.phase = if plane.height < 100. && self.waiting_for_departure {
            "Departing"
        } else if patrol {
            "Orbit"
        } else if pilot.lock >= 1. {
            "Locked"
        } else if view < 0. {
            "Turning"
        } else {
            "Pursuit"
        };
        let mut requests = Vec::new();
        pilot.triggers(plane, dt, self.elapsed, get("close") > 0., &mut requests);
        for shot in requests {
            self.serial += 1;
            self.shots
                .push(Piece::launch(self.serial, shot, i, plane, pilot, dt));
        }
        Ok(())
    }
}

impl Pilot {
    // Score a sustained loss of flight with disabling game damage. Keep the
    // match running without integrating a tumbling wreck through ground contact.
    fn out(&mut self, plane: &Aircraft, dt: f64) -> bool {
        let descent = self
            .last_height
            .replace(plane.height)
            .unwrap_or(plane.height)
            - plane.height;
        if plane.crashed
            || (self.health < 100 && descent > dt * 12. && plane.height - descent <= 2.4)
        {
            return true;
        }
        let disabled = self.components.iter().take(6).any(|hp| *hp < 30);
        let slow = self.last.is_some_and(|p| {
            let travel = offset(plane.position, p);
            dot(travel, travel) < (45. * dt).powi(2)
        });
        if dt > 0. {
            self.disabled_time = if disabled && slow && descent > 2. * dt {
                self.disabled_time + dt
            } else {
                0.
            };
        }
        self.disabled_time >= 1.5
    }

    fn triggers(
        &mut self,
        plane: Aircraft,
        dt: f64,
        elapsed: f64,
        close: bool,
        requests: &mut Vec<Shot>,
    ) {
        self.rack_wait -= dt;
        let rocket = if plane.manual {
            plane.missile && !self.pressed
        } else {
            elapsed > 5.
        };
        self.pressed = plane.missile;
        if dt <= 0. {
            return;
        }
        if plane.height >= 15.
            && rocket
            && (plane.manual || self.lock >= 1.)
            && self.rack != 0
            && self.rack_wait <= 0.
        {
            // Alternate right and left from the tips inward. Skip dropped stores.
            let slot = [2, 1, 4, 3, 6, 5]
                .into_iter()
                .find(|slot| self.rack & (1 << (slot - 1)) != 0)
                .expect("nonempty rack");
            self.rack &= !(1 << (slot - 1));
            self.missiles = self.rack.count_ones() as u8;
            self.rack_wait = if plane.manual { 0.6 } else { 7. };
            requests.push(Shot::Missile { slot });
        }
        let burst = (plane.manual || plane.height >= 15.)
            && self.rounds > 0
            && if plane.manual { plane.cannon } else { close };
        self.spin = (self.spin + dt * if burst { 8. } else { -4. }).clamp(0., 1.);
        let turns = self.spin * 100. * dt;
        self.drum = (self.drum + turns / 6.).fract();
        if !burst {
            self.gun_phase = 0.;
            return;
        }
        let appearance = |rounds: u16| {
            CannonFlash::Input {
                rounds: rounds.into(),
            }
            .project()
        };
        self.flash = appearance(self.rounds).duration;
        // A frame can contain several shots. Integrate the fractional round
        // count, giving each entity its own birth time inside the frame.
        let credit = self.gun_phase + turns;
        for n in 1..=(credit.floor() as u16).min(self.rounds) {
            let delay = (f64::from(n) - self.gun_phase) * dt / turns;
            let tracer = appearance(self.rounds).tracer > 0.;
            self.rounds -= 1;
            requests.push(Shot::Round { tracer, delay });
        }
        self.gun_phase = credit.fract();
    }
}

#[cfg(all(feature = "browser", target_arch = "wasm32"))]
#[wasm_bindgen]
impl Arena {
    #[wasm_bindgen(constructor)]
    pub fn open(teams: &[u8], armed: bool) -> Result<Arena, String> {
        Self::new(teams, armed)
    }
    pub fn sprites(&self) -> Result<Vec<u8>, String> {
        particles::sprites()
    }
    pub fn stores(&self) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(self.mounts())?)
    }
    pub fn tick_fleet(&mut self, dt: f64, values: &[f64]) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(&self.commit(dt, values)?)?)
    }
    pub fn snapshot(&self) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(self)?)
    }
    pub fn step(&mut self, dt: f64, snapshot: JsValue) -> Result<JsValue, JsValue> {
        let flight: Vec<Aircraft> = serde_wasm_bindgen::from_value(snapshot)?;
        self.advance(dt, &flight)?;
        self.snapshot()
    }
}
