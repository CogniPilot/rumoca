//! Project the match bus to the same event clips and cue loops as the web player.
use super::super::{Picker, catalog::Item, combat::enu, session::formation::Snapshot, teams::Mode};
use bevy::prelude::*;
use rumoca_lab::{
    audio::{ClipPath, Track},
    traffic::formation::radio::{SoundBurst, SoundEvent, SoundFrame, SoundShot},
};
use serde::Deserialize;
use std::path::Path;

#[derive(Clone, Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub struct Effect {
    cue: u8,
    clip: String,
    volume: f32,
    events: Vec<String>,
    reference_distance: f32,
    max_distance: f32,
    repeat: f64,
    delay: f64,
    listener: bool,
    speech: bool,
    priority: bool,
}

impl Effect {
    fn responds(&self, kind: &str) -> bool {
        self.events.iter().any(|event| event == kind)
    }
    fn gains(&self, eye: &Transform, source: Vec3) -> (f32, f32) {
        if self.cue != 0 || self.listener {
            return (self.volume, 0.);
        }
        rumoca_lab::audio::event_gains(
            (source - eye.translation).to_array(),
            eye.right().to_array(),
            self.volume,
            self.reference_distance,
            self.max_distance,
        )
    }
}

pub(super) fn track(audio: &Path, clip: &str, repeat: bool) -> Option<Track> {
    let ClipPath::Entity(name) = ClipPath::parse(clip)? else {
        return None;
    };
    Some(Track::new(audio.join(name), repeat))
}

struct Source {
    seat: usize,
    track: Track,
    effect: Effect,
    position: Vec3,
    at: Option<f64>,
    burst: f64,
}

pub(super) struct Listener<'a> {
    pub eye: &'a Transform,
    pub cockpit: bool,
    pub level: f32,
    pub speech: bool,
    pub manual: bool,
    pub now: f64,
}

impl Source {
    fn present(&mut self, active: bool, listener: &Listener<'_>) {
        let e = &self.effect;
        let (volume, pan) = e.gains(listener.eye, self.position);
        let trigger = self.at.is_some_and(|t| t <= listener.now);
        let audible = active && (!e.speech || listener.speech);
        if trigger || !audible || listener.level == 0. {
            self.at = None;
        }
        self.track.present(
            if audible { listener.level * volume } else { 0. },
            pan,
            trigger && audible,
        );
    }

    fn fire(&mut self, position: [f64; 3], now: f64) {
        self.position = enu(position);
        self.at = Some(now + self.effect.delay);
    }

    fn gun(&mut self, frame: &Snapshot, now: f64) {
        let i = self.seat;
        let burst = SoundBurst {
            elapsed: frame.arena.elapsed(),
            lastStart: self.burst,
            spacing: self.effect.repeat,
            flash: frame.arena.pilots()[i].flash,
        }
        .project();
        self.burst = burst.nextStart;
        if burst.fire > 0. {
            self.fire(frame.planes[i].body.position, now);
        }
        self.position = enu(frame.planes[i].body.position);
    }
}

#[derive(Default)]
pub(in crate::launch) struct Effects {
    emitters: Vec<Source>,
    shot: u32,
    event: u32,
    elapsed: f64,
    finished: bool,
    cabin_launch: bool,
    cabin_hit: bool,
}

impl Effects {
    pub(super) fn bind(&mut self, item: &Item, seats: usize) {
        *self = Self::default();
        if seats == 0 {
            return;
        }
        for e in &item.match_audio {
            let count = if e.cue != 0 || e.speech { 1 } else { seats };
            for seat in 0..count {
                let Some(track) = track(&item.audio_directory, &e.clip, e.cue != 0) else {
                    continue;
                };
                self.cabin_launch |= e.responds("cabinLaunch");
                self.cabin_hit |= e.responds("cabinHit");
                self.emitters.push(Source {
                    seat,
                    track: if e.priority || e.speech {
                        track.priority(e.speech)
                    } else {
                        track
                    },
                    effect: e.clone(),
                    position: Vec3::ZERO,
                    at: None,
                    burst: -1.,
                });
            }
        }
    }

    pub(super) fn tracks(&self) -> impl Iterator<Item = &Track> {
        self.emitters.iter().map(|e| &e.track)
    }

    pub(super) fn update(&mut self, frame: &Snapshot, listener: &Listener<'_>) {
        let arena = &frame.arena;
        if self.emitters.is_empty() {
            return;
        }
        let current = &arena.pilots()[frame.focus];
        let sound = SoundFrame {
            elapsed: arena.elapsed(),
            previousElapsed: self.elapsed,
            finished: f64::from(arena.winner().is_some()),
            wasFinished: f64::from(self.finished),
            health: f64::from(current.health),
            tone: f64::from(current.tone),
        }
        .project();
        self.finished = arena.winner().is_some();
        if sound.restart > 0. {
            self.shot = 0;
            self.event = 0;
            for source in &mut self.emitters {
                source.burst = -1.;
                source.at = None;
            }
        }
        self.elapsed = arena.elapsed();
        self.events(frame, listener);
        let tone = sound.audibleTone as u8;
        for source in &mut self.emitters {
            if source.seat >= frame.planes.len() {
                continue;
            }
            if source.effect.responds("cannon") {
                source.gun(frame, listener.now);
            }
            let active = source.effect.cue == 0 || source.effect.cue == tone;
            source.present(active, listener);
        }
    }

    fn events(&mut self, frame: &Snapshot, listener: &Listener<'_>) {
        let mut newest = self.shot;
        for shot in frame.arena.pieces() {
            newest = newest.max(shot.id);
            let route = SoundShot {
                id: shot.id.into(),
                seen: self.shot.into(),
                missile: shot.missile.into(),
                owner: shot.owner as f64,
                focus: frame.focus as f64,
                cockpit: listener.cockpit.into(),
                hasInterior: self.cabin_launch.into(),
            }
            .project();
            if route.launch <= 0. {
                continue;
            }
            let kind = if route.interior > 0. {
                "cabinLaunch"
            } else {
                "launch"
            };
            for s in &mut self.emitters {
                if s.seat == shot.owner && s.effect.responds(kind) {
                    s.fire(shot.origin, listener.now);
                }
            }
        }
        self.shot = newest;
        for event in frame.arena.events() {
            let route = SoundEvent {
                id: event.id.into(),
                seen: self.event.into(),
                plane: event.plane as f64,
                focus: frame.focus as f64,
                cockpit: listener.cockpit.into(),
                manual: (listener.manual && frame.focus == 0).into(),
                speech: listener.speech.into(),
                burst: (event.kind == "burst").into(),
                damaged: event.part.is_some().into(),
                hasInterior: self.cabin_hit.into(),
            }
            .project();
            if route.fresh <= 0. {
                continue;
            }
            self.event = event.id;
            let kind = if route.interior > 0. {
                "cabinHit"
            } else {
                event.kind
            };
            for s in &mut self.emitters {
                let selected = if s.effect.speech {
                    route.confirmation > 0.
                } else {
                    s.seat == event.plane
                };
                if selected && s.effect.responds(kind) {
                    s.fire(event.position, listener.now);
                }
            }
        }
    }
}

impl Picker {
    pub(super) fn listener<'a>(
        &self,
        eye: &'a Transform,
        level: f32,
        now: f64,
        cockpit: bool,
    ) -> Listener<'a> {
        Listener {
            eye,
            level,
            now,
            speech: self.active(rumoca_lab::actions::Id::Voice),
            manual: self.formation == Some(Mode::Fly),
            cockpit,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn world_events_pan_and_fade_while_cabin_stays_centered() {
        let eye = Transform::default();
        let mut sound = Effect {
            volume: 1.,
            reference_distance: 50.,
            max_distance: 600.,
            ..default()
        };
        let (level, pan) = sound.gains(&eye, -Vec3::X * 50.);
        assert!((level - 0.707).abs() < 0.001);
        assert_eq!(pan, -1.);
        assert_eq!(sound.gains(&eye, Vec3::X * 610.), (0., 0.));
        sound.listener = true;
        assert_eq!(sound.gains(&eye, Vec3::X * 610.), (1., 0.));
    }
}
