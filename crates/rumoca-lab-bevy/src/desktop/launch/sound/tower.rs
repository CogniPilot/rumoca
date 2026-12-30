//! Connect recorded airport exchanges to the session's voice controls and mixer.
use super::super::{catalog::Item, cockpit::Instruments, teams::Mode};
use super::{Catalog, Id, Picker, Runtime};
use bevy::prelude::*;
use rumoca_lab::{
    audio::Track,
    deck::{TOWER_RECORDINGS, TowerExchange},
};
use serde::Deserialize;
use std::{path::Path, sync::LazyLock};

#[derive(Deserialize)]
struct Recordings {
    calls: Vec<[String; 3]>,
    lead: Vec<Vec<f32>>,
    pilots: Vec<[String; 2]>,
    controllers: Vec<[String; 2]>,
    prefix: String,
    extension: String,
}

static BANK: LazyLock<Recordings> =
    LazyLock::new(|| serde_json::from_str(TOWER_RECORDINGS).expect("generated tower recordings"));

impl Recordings {
    fn clips(&self) -> impl Iterator<Item = String> + '_ {
        self.calls.iter().flat_map(move |[call, ..]| {
            self.pilots.iter().flat_map(move |[_, pilot]| {
                self.controllers.iter().map(move |[_, controller]| {
                    format!("{}{call}{pilot}{controller}{}", self.prefix, self.extension)
                })
            })
        })
    }
}

#[derive(Resource, Default)]
pub(in crate::launch) struct Tower {
    clips: Vec<Track>,
    observed: f32,
    current: usize,
    started: f64,
    pilot: usize,
    controller: usize,
    speaker: usize,
}

impl Tower {
    pub(in crate::launch) fn available(dir: &Path) -> bool {
        BANK.clips().all(|file| dir.join(file).is_file())
    }

    pub(in crate::launch) fn supported(world: &Item, panel: Option<&rumoca_lab::Panel>) -> bool {
        world.has_tower
            && panel.is_some_and(|p| {
                p.readouts
                    .iter()
                    .any(|readout| readout.output_name == "towerTransmission")
            })
    }

    pub(super) fn tracks(&self) -> impl Iterator<Item = &Track> {
        self.clips.iter()
    }

    pub(in crate::launch) fn caption(&self) -> &str {
        self.current
            .checked_sub(1)
            .map_or("", |i| BANK.calls[i][self.speaker].as_str())
    }

    pub(super) fn update(
        &mut self,
        catalog: &Catalog,
        picker: &Picker,
        runtime: &Runtime,
        panel: &Instruments,
        level: f32,
    ) {
        let world = &catalog.worlds[picker.world];
        let controls = runtime
            .controls()
            .or(catalog.entities[picker.entity].panel.as_ref());
        if !Self::supported(world, controls) {
            if !self.clips.is_empty() {
                *self = Self::default();
            }
            return;
        }
        // The music station can open the shared mixer before the first instrument sample.
        let trigger = runtime.read("towerTransmission").unwrap_or_default();
        if self.clips.is_empty() {
            self.clips = BANK
                .clips()
                .map(|file| Track::new(world.audio_directory.join(file), false).priority(true))
                .collect();
        }
        let receiving = runtime.team.as_ref().is_none_or(|team| {
            !panel.receiving(team.radio_side(picker.formation == Some(Mode::Fly)))
        });
        let state = TowerExchange {
            trigger,
            observed: self.observed,
            request: runtime.read("towerCall").unwrap_or_default(),
            current: self.current as f32,
            receiving: f32::from(receiving),
            elapsed: (runtime.time - self.started) as f32,
            lead: self
                .current
                .checked_sub(1)
                .map_or(0., |i| BANK.lead[i][self.pilot]),
            count: BANK.calls.len() as f32,
            volume: picker
                .overlay
                .preferences
                .value(Id::AtcVolume)
                .parse()
                .unwrap_or_default(),
        }
        .project();
        self.observed = trigger;
        self.current = state.selected as usize;
        self.speaker = state.speaker as usize;
        let start = state.admitted > 0.;
        if start {
            self.started = runtime.time;
            let voice = |options: &[[String; 2]], id| {
                let value = picker.overlay.preferences.value(id);
                options
                    .iter()
                    .position(|[name, _]| name == value)
                    .unwrap_or_default()
            };
            self.pilot = voice(&BANK.pilots, Id::PilotVoice);
            self.controller = voice(&BANK.controllers, Id::TowerVoice);
        }
        let selected = self.current.checked_sub(1).map(|i| {
            (i * BANK.pilots.len() + self.pilot) * BANK.controllers.len() + self.controller
        });
        for (index, track) in self.clips.iter().enumerate() {
            let gain = if Some(index) == selected {
                level * state.gain
            } else {
                0.
            };
            track.present(gain, 0., start && gain > 0.);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn recordings_match_the_shared_call_order_and_voice_lengths() {
        let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../modelica/packs/RumPakStd/Worlds/PurdueAirport/Resources/Audio");
        assert!(Tower::available(&dir));
        assert_eq!(BANK.calls.len(), BANK.lead.len());
        assert!(
            BANK.lead
                .iter()
                .all(|durations| durations.len() == BANK.pilots.len())
        );
        assert_eq!(BANK.clips().count(), 16);
        let mut tower = Tower {
            current: 1,
            speaker: 1,
            ..default()
        };
        assert!(tower.caption().starts_with("Falcon One"));
        tower.speaker = 2;
        assert!(tower.caption().starts_with("Tower"));
        tower.current = 0;
        assert!(tower.caption().is_empty());
    }

    #[test]
    fn new_requests_are_ignored_mid_exchange_and_when_off_frequency() {
        let request = |elapsed, receiving| {
            TowerExchange {
                trigger: 2.,
                observed: 1.,
                request: 3.,
                current: 1.,
                receiving,
                elapsed,
                lead: 6.,
                count: 4.,
                volume: 75.,
            }
            .project()
        };
        let busy = request(7., 1.);
        assert_eq!((busy.admitted, busy.selected, busy.speaker), (0., 1., 2.));
        let next = request(13.5, 1.);
        assert_eq!(
            (next.admitted, next.selected, next.speaker, next.gain),
            (1., 3., 1., 0.75)
        );
        let away = request(14., 0.);
        assert_eq!((away.admitted, away.selected, away.gain), (0., 0., 0.));
    }
}
