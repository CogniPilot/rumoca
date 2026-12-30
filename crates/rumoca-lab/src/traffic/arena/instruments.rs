//! One committed flight-deck sample for the selected seat, in FlightDeck order.
use super::{Arena, Pilot};
use crate::deck::{CONTACTS, EQUIPMENT, TRAILS};
use std::{collections::BTreeMap, sync::LazyLock};

const CONTACT_FIELDS: usize = 5;
const TRAIL_FIELDS: usize = 4;
const TRACKS: usize = CONTACT_FIELDS * CONTACTS.len();
const CHANNELS: usize = EQUIPMENT.len() + TRACKS + TRAIL_FIELDS * TRAILS.len();

pub struct MatchInstruments(Vec<f64>);

impl MatchInstruments {
    fn names() -> impl Iterator<Item = &'static str> {
        EQUIPMENT
            .into_iter()
            .chain(CONTACTS.as_flattened().iter().copied())
            .chain(TRAILS.as_flattened().iter().copied())
    }

    pub fn read(&self, signal: &str) -> Option<f32> {
        static SLOTS: LazyLock<BTreeMap<&str, usize>> = LazyLock::new(|| {
            MatchInstruments::names()
                .enumerate()
                .map(|(i, name)| (name, i))
                .collect()
        });
        signal.strip_prefix("match.")?;
        Some(SLOTS.get(signal).map_or(0., |&i| self.0[i] as f32))
    }
}

impl Arena {
    pub fn instruments(&self, focus: usize) -> Option<MatchInstruments> {
        let pilot = self.pilots.get(focus)?;
        let mut sample = MatchInstruments(vec![0.; CHANNELS]);
        if self.armed {
            let (equipment, markers) = sample.0.split_at_mut(EQUIPMENT.len());
            let (contacts, trails) = markers.split_at_mut(TRACKS);
            equipment.copy_from_slice(&self.equipment(pilot));
            self.contacts(focus, pilot, contacts);
            self.trails(focus, pilot, trails);
        }
        Some(sample)
    }

    fn equipment(&self, pilot: &Pilot) -> [f64; EQUIPMENT.len()] {
        // A pilot's radio stays on the original team after losing the aircraft.
        let first = &self.pilots[0];
        let team = if first.manual { first.team } else { pilot.team };
        let d = &pilot.defense;
        let [lw, rw, lt, rt, fin, engine, tank] = pilot.components.map(f64::from);
        [
            1.,
            pilot.health.into(),
            pilot.rack.into(),
            pilot.missiles.into(),
            pilot.rounds.into(),
            pilot.lock,
            d.chaff.into(),
            d.flares.into(),
            d.tracked.into(),
            d.incoming.into(),
            lw,
            rw,
            lt,
            rt,
            fin,
            engine,
            tank,
            team.into(),
        ]
    }

    fn contacts(&self, focus: usize, pilot: &Pilot, data: &mut [f64]) {
        // Keep roster slots stable as aircraft leave the formation.
        let slots = data.as_chunks_mut::<CONTACT_FIELDS>().0;
        for (i, (slot, c)) in slots.iter_mut().zip(&pilot.contacts).enumerate() {
            let other = &self.pilots[i];
            if i != focus && other.health > 0 {
                *slot = [
                    side(pilot, other),
                    c.east,
                    c.north,
                    other.heading.to_degrees(),
                    (pilot.target == Some(i)).into(),
                ];
            }
        }
    }

    fn trails(&self, focus: usize, pilot: &Pilot, data: &mut [f64]) {
        let Some([east, north, _]) = pilot.last else {
            return;
        };
        // A full panel must still show missiles tracking the viewer first.
        let shots = [true, false].into_iter().flat_map(|incoming| {
            self.shots
                .iter()
                .filter(move |shot| shot.missile && (shot.target == Some(focus)) == incoming)
        });
        let slots = data.as_chunks_mut::<TRAIL_FIELDS>().0;
        for (slot, shot) in slots.iter_mut().zip(shots) {
            *slot = [
                side(pilot, &self.pilots[shot.owner]),
                shot.position[0] - east,
                shot.position[1] - north,
                shot.direction[0].atan2(shot.direction[1]).to_degrees(),
            ];
        }
    }
}

fn side(viewer: &Pilot, other: &Pilot) -> f64 {
    if viewer.team == other.team { 1. } else { 2. }
}

#[cfg(all(feature = "browser", target_arch = "wasm32"))]
use wasm_bindgen::prelude::*;

#[cfg(all(feature = "browser", target_arch = "wasm32"))]
#[wasm_bindgen]
impl Arena {
    pub fn instrument_names(&self) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(
            &MatchInstruments::names().collect::<Vec<_>>(),
        )?)
    }

    pub fn instrument_values(&self, focus: usize) -> Result<Vec<f64>, String> {
        self.instruments(focus)
            .map(|sample| sample.0)
            .ok_or_else(|| "Unknown aircraft seat".into())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::traffic::arena::{Aircraft, Piece, Shot};

    #[test]
    fn deck_and_worker_share_signal_slots_and_keep_a_manual_pilots_radio_team() {
        let mut game = Arena::new(&[1, 2, 2, 1], true).unwrap();
        let mut flight = [Aircraft {
            height: 700.,
            ..Default::default()
        }; 4];
        flight[0].manual = true;
        flight[0].position = [115., 283., 700.];
        flight[0].heading = 270_f64.to_radians();
        flight[1].position = [100., 300., 700.];
        game.advance(0., &flight).unwrap();
        game.pilots[1].target = Some(0);
        game.pilots[1].components = [13, 24, 35, 46, 57, 68, 79];
        game.pilots[3].health = 0;

        let sample = game.instruments(1).unwrap();
        let names = MatchInstruments::names().collect::<Vec<_>>();
        assert_eq!(names.len(), sample.0.len());
        for (&name, &value) in names.iter().zip(&sample.0) {
            assert_eq!(sample.read(name), Some(value as f32), "{name}");
        }
        assert_eq!(sample.read("hudHeading"), None);
        assert_eq!(sample.read("match.team"), Some(1.));
        assert_eq!(sample.read("match.leftTail"), Some(35.));
        assert_eq!(sample.read("match.engine"), Some(68.));
        assert_eq!(sample.read("match.0.selected"), Some(1.));
        assert_eq!(sample.read("match.0.side"), Some(2.));
        assert_eq!(sample.read("match.0.east"), Some(15.));
        assert_eq!(sample.read("match.0.north"), Some(-17.));
        assert_eq!(sample.read("match.0.heading"), Some(270.));
        assert_eq!(sample.read("match.1.side"), Some(0.));
        assert_eq!(sample.read("match.2.side"), Some(1.));
        assert_eq!(sample.read("match.3.side"), Some(0.));
        assert!(game.instruments(4).is_none());
        flight[0].manual = false;
        game.advance(0., &flight).unwrap();
        assert_eq!(game.instruments(1).unwrap().read("match.team"), Some(2.));
    }

    #[test]
    fn incoming_missiles_take_priority_and_expired_markers_leave_empty_slots() {
        let mut game = Arena::new(&[1, 2], true).unwrap();
        let plane = Aircraft {
            position: [50., -12., 100.],
            height: 100.,
            ..Default::default()
        };
        game.advance(0., &[plane; 2]).unwrap();
        let mut missile = Piece::launch(
            0,
            Shot::Missile { slot: 1 },
            0,
            plane,
            &game.pilots[0],
            0.04,
        );
        game.shots.resize(TRAILS.len(), missile.clone());
        missile.owner = 1;
        missile.target = Some(0);
        missile.position = [40., 20., 100.];
        missile.direction = [-1., 0., 0.];
        game.shots.push(missile.clone());
        missile.missile = false;
        game.shots.insert(0, missile);
        let sample = game.instruments(0).unwrap();
        assert_eq!(sample.read("match.trail0.side"), Some(2.));
        assert_eq!(sample.read("match.trail0.east"), Some(-10.));
        assert_eq!(sample.read("match.trail0.north"), Some(32.));
        assert_eq!(sample.read("match.trail0.heading"), Some(-90.));
        assert_eq!(sample.read("match.trail1.side"), Some(1.));
        game.shots.clear();
        assert_eq!(
            game.instruments(0).unwrap().read("match.trail0.side"),
            Some(0.)
        );
        let unarmed = Arena::new(&[1], false).unwrap();
        assert!(unarmed.instruments(0).unwrap().0.iter().all(|&v| v == 0.));
    }
}
