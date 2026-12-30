//! Project the same committed observations onto the deck and the world.
use super::{Arena, Frame, Member, Pilot, clock};
use crate::launch::volumes;
use rumoca_lab::traffic::arena::{Aircraft, MatchInstruments};
use rumoca_lab::traffic::formation::radio::{MatchDamage, MatchStatus, RadioListener};
use rumoca_lab::{deck, traffic::formation::Director as FlightDirector};
use std::fmt::Write as _;
use std::io;
use std::time::Instant;

pub struct Snapshot {
    pub focus: usize,
    pub arena: Arena,
    instruments: MatchInstruments,
    pub planes: Vec<Airframe>,
    pub watching: bool,
    pub since: f64,
    notice: &'static str,
}

pub struct Airframe {
    pub name: String,
    pub body: Aircraft,
    pub terrain_alert: bool,
    pub pose: [f64; 7],
    pub links: Vec<[f64; 7]>,
    pub flow: Vec<(&'static str, f32)>,
}

#[derive(Default)]
pub(super) struct Director {
    camera: FlightDirector,
    bindings: Option<volumes::Bindings>,
    notice: Option<(Instant, usize)>,
}

impl Director {
    pub(super) fn rate(&self, requested: f64, arena: &Arena) -> f64 {
        clock::FleetRate {
            requested,
            showingLoss: self.camera.showing_loss().into(),
            decided: arena.winner().is_some().into(),
        }
        .project()
        .rate
    }

    pub(super) fn acknowledge(&mut self, tapped: bool, rack: u8, pilot: &Pilot, low: bool) {
        let notice = clock::FleetNotice {
            tapped: tapped.into(),
            previousRack: rack.into(),
            rack: pilot.rack.into(),
            missiles: pilot.missiles.into(),
            low: low.into(),
        }
        .project();
        if notice.message > 0. {
            self.notice = Some((Instant::now(), notice.message as usize));
        }
    }

    fn message(&self, focus: usize, arena: &Arena) -> &'static str {
        let Some((opened, id)) = self.notice else {
            return "";
        };
        let note = clock::MatchNotice {
            focus: focus as f64,
            winner: arena.winner().map_or(-1., f64::from),
            nowMs: opened.elapsed().as_secs_f64() * 1000.,
            openedMs: 0.,
            duration: deck::NOTICE_TIME,
        }
        .project();
        if note.visible > 0. {
            deck::LAUNCH_MESSAGES[id]
        } else {
            ""
        }
    }

    pub(super) fn display(
        &mut self,
        arena: &Arena,
        group: &[Member],
        initial: bool,
    ) -> io::Result<Frame> {
        let focus = self.camera.choose(arena, None);
        let subject = &group[focus];
        let bindings = self
            .bindings
            .get_or_insert_with(|| volumes::Bindings::new(&subject.panel));
        let planes = group
            .iter()
            .map(|m| {
                let sample = m.panel.sample(&m.values).map_err(io::Error::other)?;
                Ok(Airframe {
                    body: m.observation,
                    terrain_alert: m.terrain_alert,
                    name: m.seat.name.clone(),
                    pose: *sample.pose,
                    links: sample.links.to_vec(),
                    flow: bindings.capture(sample.readouts),
                })
            })
            .collect::<io::Result<Vec<_>>>()?;
        let mut snapshot = Snapshot::new(arena.clone(), planes, focus, self.camera.since());
        snapshot.notice = self.message(focus, arena);
        Ok(Frame {
            time: arena.elapsed(),
            values: subject.values.clone(),
            surface: None,
            groups: initial.then(|| subject.fields.instances().to_vec()),
            input_names: initial.then(|| group[0].names.clone()),
            instances: subject.instances.clone(),
            points: subject.points.clone(),
            boxes: subject.scenery.active().to_vec(),
            team: Some(snapshot),
        })
    }
}

impl Snapshot {
    pub fn new(arena: Arena, planes: Vec<Airframe>, focus: usize, since: Option<f64>) -> Self {
        Self {
            focus,
            instruments: arena.instruments(focus).expect("director selected a pilot"),
            arena,
            planes,
            watching: since.is_some(),
            since: since.unwrap_or_default(),
            notice: "",
        }
    }

    pub(in crate::launch) fn radio_side(&self, manual: bool) -> u8 {
        let seat = RadioListener {
            manualSeat: if manual { 0. } else { -1. },
            focus: self.focus as f64,
        }
        .project()
        .receiver as usize;
        self.arena.pilots()[seat].team
    }

    pub fn status(&self) -> String {
        let name = &self.planes[self.focus].name;
        let pilot = &self.arena.pilots()[self.focus];
        let view = MatchStatus {
            seat: self.focus as f64,
            focus: self.focus as f64,
            health: pilot.health.into(),
            hit: pilot.hit,
            burning: pilot.defense.burning,
            masked: pilot.defense.masked,
            incoming: pilot.defense.incoming.into(),
            winner: self.arena.winner().map_or(-1., f64::from),
            tone: pilot.tone.into(),
        }
        .project();
        let mut text = String::new();
        if view.result >= 0. {
            let _ = write!(text, "{}  |  ", deck::RESULTS[view.result as usize]);
        }
        if view.observer > 0. {
            let _ = write!(text, "{} ", deck::VIEWER_MESSAGES[view.observer as usize]);
        }
        text.push_str(name);
        if view.result >= 0. {
            return text;
        }
        if !self.notice.is_empty() {
            let _ = write!(text, "  |  {}", self.notice);
        }
        let status = deck::MATCH_MESSAGES[view.status as usize];
        let _ = write!(
            text,
            "  |  {}",
            if status.is_empty() {
                pilot.phase
            } else {
                status
            }
        );
        if self.arena.armed() && view.active > 0. {
            let _ = write!(
                text,
                "  |  {}%  |  {} MSL  ·  {} GUN",
                pilot.health, pilot.missiles, pilot.rounds
            );
            for (name, value) in deck::SYSTEM_NAMES.into_iter().zip(pilot.components) {
                let condition = MatchDamage {
                    health: value.into(),
                }
                .project();
                if condition.show > 0. {
                    let _ = write!(text, "  ·  {name} {value}%");
                }
            }
        }
        text
    }

    pub fn read(&self, signal: &str) -> Option<f32> {
        self.instruments.read(signal)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    #[test]
    fn rejected_launch_is_visible_to_the_original_pilot_for_the_deck_interval() {
        let arena = Arena::new(&[1, 2], true).unwrap();
        let pilot = &arena.pilots()[0];
        let mut director = Director::default();
        director.acknowledge(true, pilot.rack - 1, pilot, true);
        assert_eq!(director.message(0, &arena), "");
        director.acknowledge(true, pilot.rack, pilot, true);
        assert_eq!(director.message(0, &arena), deck::LAUNCH_MESSAGES[2]);
        assert_eq!(director.message(1, &arena), "");
        director.acknowledge(false, pilot.rack, pilot, false);
        assert_eq!(director.message(0, &arena), deck::LAUNCH_MESSAGES[2]);
        director.notice.as_mut().unwrap().0 -= Duration::from_secs_f64(deck::NOTICE_TIME + 1.);
        assert_eq!(director.message(0, &arena), "");
    }
}
