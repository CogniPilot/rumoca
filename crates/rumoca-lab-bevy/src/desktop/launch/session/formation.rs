//! Coordinator for local air matches. Issue each tick to all active
//! participants before waiting for replies. A partial tick is never presented.
use super::super::{Catalog, Picker, teams::Flight};
use super::{Frame, Frames, OutputQuery, Port, Process, Request, Session, obstacles};
use rumoca_lab::{
    Panel,
    actions::Phase,
    scenery::{
        Scenery,
        shore::{Shore, WaterContacts},
    },
    timing::{Measurement, Work, WorkerSchedule},
    traffic::{
        arena::{Aircraft, Arena, Pilot},
        formation::{Seat, clock},
    },
};
use serde_json::json;
use std::{
    io::{self, Write},
    sync::{
        Mutex,
        mpsc::{Receiver, RecvTimeoutError, SyncSender},
    },
    time::{Duration, Instant},
};
mod controls;
mod display;
pub use controls::{AirframeKeys, Triggers};
#[cfg(test)]
pub use display::Airframe;
pub use display::Snapshot;

struct Member {
    seat: Seat,
    port: Port,
    scenery: Scenery,
    contacts: WaterContacts,
    names: Vec<String>,
    fields: OutputQuery,
    query: String,
    step_and_read: String,
    initial_pilot: Option<rumoca_lab::traffic::Circuit>,
    panel: Panel,
    armed: bool,
    departing: bool,
    low: bool,
    losses: [u8; 7],
    observation: Aircraft,
    terrain_alert: bool,
    values: Vec<f64>,
    points: Vec<f32>,
    instances: Vec<f64>,
}

impl Session {
    pub fn formation(c: &Catalog, s: &Picker) -> io::Result<Self> {
        let flights = s.lineup(c).map_err(io::Error::other)?;
        let entity = &c.entities[s.entity];
        let panel = entity
            .panel
            .clone()
            .ok_or_else(|| io::Error::other("Missing flight panel"))?;
        let links = entity.links.len();
        let solids = obstacles(&c.worlds[s.world].tiles);
        let shore = c.worlds[s.world].shore.clone();
        let armed = !s.unarmed;
        let mut children = Vec::new();
        let mut ports = Vec::new();
        for Flight {
            seat,
            point,
            binding,
            fidelity,
        } in flights
        {
            let (child, port) = Process::spawn(c, s, &binding, point, fidelity)?;
            children.push(child);
            ports.push((seat, port));
        }
        Ok(Self::launch(children, move |rx, output, tx| {
            let mut group = Vec::new();
            for (seat, port) in ports {
                group.push(Member::open(
                    seat,
                    port,
                    panel.clone(),
                    links,
                    solids.clone(),
                    &shore,
                    armed,
                )?);
            }
            run(&mut group, rx, output, tx)
        }))
    }
}

impl Member {
    fn open(
        seat: Seat,
        mut port: Port,
        mut panel: Panel,
        links: usize,
        solids: Vec<[f64; 7]>,
        shore: &Shore,
        armed: bool,
    ) -> io::Result<Self> {
        panel.reset();
        let (scenery, names, mut fields) = port.setup(panel.outputs(true, links), solids)?;
        let contacts = shore.bind(&names, &mut fields).map_err(io::Error::other)?;
        panel.connect(&names).map_err(io::Error::other)?;
        let observation = Aircraft::default();
        if armed {
            fields.observe_carried(observation.carried.len());
        }
        let tick = clock::tick_seconds();
        let query = json!({"command":"values","names":fields.names}).to_string();
        writeln!(port.writer, "{query}")?;
        Ok(Self {
            initial_pilot: seat.pilot.clone(),
            seat,
            port,
            scenery,
            contacts,
            names,
            fields,
            step_and_read: format!("\n{}\n{query}\n", json!({"command":"step","dt":tick})),
            query,
            panel,
            armed,
            departing: false,
            low: false,
            losses: [100; 7],
            observation,
            terrain_alert: false,
            values: Vec::new(),
            points: Vec::new(),
            instances: Vec::new(),
        })
    }

    fn receive(&mut self, initial: bool) -> io::Result<(Instant, Duration)> {
        if !initial {
            self.port.read("ok")?;
            self.port.read_step()?;
        }
        let readback = Instant::now();
        let (_, values) = self.port.observe()?;
        let mut row = self.fields.decode(values).map_err(io::Error::other)?;
        self.contacts.observe(&mut row).map_err(io::Error::other)?;
        if self.armed {
            let carried = row
                .len()
                .checked_sub(self.observation.carried.as_flattened().len())
                .ok_or_else(|| io::Error::other("Missing carried poses"))?;
            self.observation
                .carried
                .as_flattened_mut()
                .copy_from_slice(&row[carried..]);
            row.truncate(carried);
        }
        self.instances = self.fields.split_instances(&mut row);
        self.points = self
            .fields
            .split_paths(&mut row)
            .map_err(io::Error::other)?;
        self.values = row;
        if initial {
            self.panel
                .initialize(&self.values)
                .map_err(io::Error::other)?;
        }
        let sample = self.panel.sample(&self.values).map_err(io::Error::other)?;
        let read = |key: &str| {
            self.panel
                .readouts
                .iter()
                .position(|r| r.output_name == key)
                .map(|k| sample.readouts[k])
                .ok_or_else(|| io::Error::other(format!("Missing {key}")))
        };
        let a = &mut self.observation;
        a.position = sample.pose[..3].try_into().unwrap();
        a.height = read("heightAboveAirport")?;
        let flight = clock::observation(
            read("hudHeading")?,
            read("hudPitch")?,
            a.height,
            read("crashTime")?,
            read("terrainAlert").unwrap_or_default(),
            read("pullUpAlert").unwrap_or_default(),
        )
        .map_err(io::Error::other)?;
        a.heading = flight.heading;
        a.pitch = flight.pitch;
        a.bank = read("hudBank")?;
        a.crashed = flight.crashed;
        a.manual = self.seat.pilot.is_none();
        self.terrain_alert = flight.terrain_alert;
        self.low = flight.low;
        self.departing = clock::FleetDeparture {
            starting: initial.into(),
            onRunway: flight.on_runway.into(),
            climbed: flight.climbed.into(),
            departing: self.departing.into(),
        }
        .project()
        .nextDeparture
            > 0.;
        Ok((readback, readback.elapsed()))
    }

    fn dispatch(&mut self, state: &Pilot, request: &Request) -> io::Result<()> {
        let command = clock::FleetDispatch {
            sampling: 1.,
            manual: self.observation.manual.into(),
            departing: self.departing.into(),
            changed: (self.losses != state.components).into(),
        }
        .project();
        let position = self.observation.position;
        let mut inputs = if let Some(pilot) = &mut self.seat.pilot {
            if command.follow > 0. {
                pilot.follow(&state.reference).map_err(io::Error::other)?;
            }
            let mut inputs = self.panel.inputs();
            let feedback = self.panel.sample(&self.values).map_err(io::Error::other)?;
            pilot
                .step(
                    clock::tick_seconds(),
                    position,
                    &self.panel,
                    feedback.readouts,
                    &mut inputs,
                )
                .map_err(io::Error::other)?;
            inputs.extend_from_slice(&request.weather);
            inputs
        } else {
            request.inputs.clone()
        };
        self.scenery
            .update(position, &mut inputs)
            .map_err(io::Error::other)?;
        self.contacts.append(&mut inputs);
        if command.sendDamage > 0. {
            self.losses = state.components;
            for (k, health) in self.losses.into_iter().enumerate() {
                inputs.push((format!("hitDamage[{}]", k + 1), clock::damage(health)));
            }
        }
        if self.port.measuring() {
            let step = serde_json::to_string(&self.port.step_command(clock::tick_seconds()))?;
            let timed = format!("\n{step}\n{}\n", self.query);
            self.port.exchange(&inputs, &timed)
        } else {
            self.port.exchange(&inputs, &self.step_and_read)
        }
    }

    fn reset(&mut self) -> io::Result<()> {
        self.scenery.reset();
        self.contacts.reset();
        self.panel.reset();
        self.losses = [100; 7];
        self.seat.pilot.clone_from(&self.initial_pilot);
        writeln!(
            self.port.writer,
            "{}\n{}",
            json!({"command":"reset"}),
            self.query
        )?;
        self.port.read("ok")?;
        Ok(())
    }
}

fn formation(group: &[Member]) -> io::Result<Arena> {
    let teams: Vec<_> = group.iter().map(|m| m.seat.team).collect();
    Arena::new(&teams, group[0].armed).map_err(io::Error::other)
}

fn active(order: Vec<usize>, pilots: &[Pilot]) -> impl Iterator<Item = usize> {
    order.into_iter().filter(move |&i| pilots[i].health > 0)
}

#[derive(Clone, Copy)]
struct Dispatch {
    start: Instant,
    sent: Instant,
}

impl Dispatch {
    fn milliseconds(self, ready: Instant, readback: Duration) -> [f64; 3] {
        // Service includes any time spent waiting for earlier replies in the collect order.
        [self.sent - self.start, ready - self.sent, readback].map(|d| d.as_secs_f64() * 1000.)
    }
}

fn exchange(
    group: &mut [Member],
    pilots: &[Pilot],
    request: &Request,
    schedule: &mut WorkerSchedule,
    pending: &mut [Option<Dispatch>],
    initial: bool,
) -> io::Result<(Instant, Duration)> {
    if !initial {
        for i in active(schedule.dispatch(), pilots) {
            let start = Instant::now();
            group[i].dispatch(&pilots[i], request)?;
            pending[i] = Some(Dispatch {
                start,
                sent: Instant::now(),
            });
        }
    }
    let dispatched = Instant::now();
    let mut readback = Duration::ZERO;
    for i in active(schedule.collect(), pilots) {
        let (ready, elapsed) = group[i].receive(initial)?;
        readback += elapsed;
        if let Some(dispatch) = pending[i].take() {
            let [send, service, read] = dispatch.milliseconds(ready, elapsed);
            schedule.observe(i, send, service, read);
        }
    }
    Ok((dispatched, readback))
}

fn run(
    group: &mut [Member],
    rx: Receiver<Request>,
    output: &Mutex<Frames>,
    timings: SyncSender<(Instant, Measurement)>,
) -> io::Result<()> {
    let mut arena = formation(group)?;
    let mut cut = display::Director::default();
    let mut request = Request::default();
    let mut deadline = Instant::now();
    let mut schedule = WorkerSchedule::new(group.len());
    let mut pending = vec![None; group.len()];
    let mut observations = Vec::with_capacity(group.len());
    let mut initial = true;
    let mut playback = 0.;
    loop {
        let start = Instant::now();
        let (dispatched, readback) = exchange(
            group,
            arena.pilots(),
            &request,
            &mut schedule,
            &mut pending,
            initial,
        )?;
        // The arena and store triggers always see the original roster, including inactive seats.
        observations.clear();
        for m in group.iter() {
            let mut aircraft = m.observation;
            request.stores.apply(&mut aircraft);
            observations.push(aircraft);
        }
        let committed = Instant::now();
        let rack = arena.pilots()[0].rack;
        arena
            .advance(
                if initial { 0. } else { clock::tick_seconds() },
                &observations,
            )
            .map_err(io::Error::other)?;
        cut.acknowledge(
            request.stores.tapped("missile"),
            rack,
            &arena.pilots()[0],
            group[0].low,
        );
        request.stores.consumed();
        let frame = cut.display(&arena, group, initial)?;
        output.lock().unwrap().offer(Ok(frame), initial);
        if !initial {
            schedule.update();
        }
        if request.profile && !initial {
            let end = Instant::now();
            let mut work = Work::default();
            work.record(Phase::Input, dispatched - start);
            work.record(
                Phase::Solve,
                (committed - dispatched).saturating_sub(readback),
            );
            work.record(Phase::Io, readback);
            work.record(Phase::Control, end - committed);
            let _ = timings.try_send((end, Measurement::job(work, clock::budget(playback))));
        }
        if initial {
            deadline = Instant::now();
        }
        let Some(rate) = next(&rx, &mut request, &mut deadline, |speed| {
            cut.rate(speed, &arena)
        }) else {
            return Ok(());
        };
        playback = rate;
        initial = request.reset;
        if initial {
            for m in group.iter_mut() {
                m.reset()?;
            }
            arena = formation(group)?;
            schedule.reset();
            cut = display::Director::default();
            request = Request::default();
        }
    }
}

fn next(
    rx: &Receiver<Request>,
    request: &mut Request,
    deadline: &mut Instant,
    rate: impl Fn(f64) -> f64,
) -> Option<f64> {
    loop {
        let now = Instant::now();
        let result = if request.speed > 0. {
            rx.recv_timeout(deadline.saturating_duration_since(now))
        } else {
            rx.recv().map_err(|_| RecvTimeoutError::Disconnected)
        };
        match result {
            Ok(mut incoming) => {
                if request.speed != incoming.speed {
                    *deadline = Instant::now();
                }
                if !incoming.reset && incoming.speed > 0. {
                    request.stores.merge(incoming.stores);
                    incoming.stores = request.stores;
                }
                *request = incoming;
                if request.reset {
                    return Some(0.);
                }
            }
            Err(RecvTimeoutError::Disconnected) => return None,
            Err(RecvTimeoutError::Timeout) => {
                let playback = rate(request.speed);
                *deadline = clock::deadline(*deadline, now, playback);
                return Some(playback);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn independent_worker_orders_skip_inactive_seats_without_renumbering() {
        let mut pilots = Arena::new(&[1, 1, 2, 2], true).unwrap().pilots().to_vec();
        pilots[1].health = 0;
        let dispatch = active(vec![3, 1, 0, 2], &pilots);
        let collect = active(vec![1, 2, 3, 0], &pilots);
        assert!(dispatch.eq([3, 0, 2]));
        assert!(collect.eq([2, 3, 0]));
    }

    #[test]
    fn service_is_measured_from_each_send_until_its_own_step_reply() {
        let start = Instant::now();
        let sent = start + Duration::from_micros(125);
        let ready = sent + Duration::from_millis(4);
        assert_eq!(
            Dispatch { start, sent }.milliseconds(ready, Duration::from_micros(250)),
            [0.125, 4., 0.25]
        );
    }
}
