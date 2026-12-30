//! One COM2 receiver. The mixer acknowledges a completed recording before
//! the next speaker can take the channel, independently of simulation speed.
use super::{
    super::session::formation::Snapshot,
    effects::{Listener, track},
};
use rumoca_lab::{
    audio::Track,
    deck,
    traffic::formation::{
        RadioSample as State,
        radio::{
            RadioClip, RadioCycle, RadioDraw, RadioReply, RadioRequest, SoundFrame, SoundShot,
            assignments, pick,
        },
    },
};
use serde::Deserialize;
use std::{collections::BTreeMap, path::Path};

#[derive(Clone, Default, Deserialize)]
pub struct Bank {
    events: Vec<String>,
    voices: Vec<Take>,
}

#[derive(Clone, Deserialize)]
struct Take {
    clip: String,
    cue: Vec<u32>,
}

impl Bank {
    pub(crate) fn component<'de, D: serde::Deserializer<'de>>(source: D) -> Result<Self, D::Error> {
        use serde::de::Error;
        let component = String::deserialize(source)?;
        let mut banks: BTreeMap<String, Self> = serde_json::from_str(include_str!(concat!(
            env!("OUT_DIR"),
            "/packages/lab/viewer/generated/radio-banks.json"
        )))
        .map_err(D::Error::custom)?;
        banks
            .remove(&component)
            .ok_or_else(|| D::Error::custom(format!("Unknown match radio component {component}")))
    }
}

impl Take {
    fn region(&self, index: usize) -> Option<(f32, f32)> {
        let [start, end] = *self.cue.get(index..index + 2)? else {
            return None;
        };
        let clip = RadioClip {
            first: start.into(),
            after: end.into(),
            samples: 0.,
            check: 0.,
        }
        .project();
        (clip.duration > 0.).then_some((clip.offset as f32, clip.duration as f32))
    }
}

struct Voice {
    sound: Track,
    take: usize,
    named: bool,
    team: u8,
}

struct Request {
    seat: usize,
    event: usize,
    key: (&'static str, i32),
    rank: f64,
    about: Option<usize>,
    rule: deck::RadioRule,
    until: f64,
}

impl Request {
    fn relevant(&self, state: &[State], now: f64) -> bool {
        state[self.seat].still_relevant(self.rule, self.about.map(|i| state[i]), now, self.until)
    }
}

#[derive(Default)]
pub(in crate::launch) struct Radio {
    bank: Bank,
    voices: Vec<Voice>,
    calls: Vec<Request>,
    next: BTreeMap<(&'static str, i32), f64>,
    team: u8,
    state: Vec<State>,
    shot: u32,
    seed: u32,
    now: f64,
    elapsed: f64,
    started: bool,
    winner: Option<u8>,
    speaker: Option<usize>,
}

impl Radio {
    pub(super) fn bind(&mut self, bank: &Bank, dir: &Path, teams: &[u8]) {
        *self = Self::default();
        if teams.is_empty() {
            return;
        }
        let slots = assignments(teams, bank.voices.len());
        let voices: Option<Vec<_>> = slots
            .into_iter()
            .zip(teams)
            .map(|(slot, &team)| {
                let (take, named) = slot?;
                let sound = track(dir, &bank.voices[take].clip, false)?.priority(true);
                Some(Voice {
                    sound,
                    take,
                    named,
                    team,
                })
            })
            .collect();
        if let Some(voices) = voices {
            self.voices = voices;
            self.bank = bank.clone();
            self.seed = std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap_or_default()
                .subsec_nanos();
        }
    }

    pub(super) fn tracks(&self) -> impl Iterator<Item = &Track> {
        self.voices.iter().map(|v| &v.sound)
    }

    fn silence(&mut self) {
        if let Some(i) = self.speaker.take() {
            self.voices[i].sound.present(0., 0., false);
        }
        self.calls.clear();
        self.next.clear();
    }

    fn say(&mut self, frame: &Snapshot, seat: usize, kind: &'static str, about: Option<usize>) {
        let Some(rule) = deck::radio_rule(kind) else {
            return;
        };
        let request = RadioRequest {
            seat: seat as f64,
            perSeat: rule.per_seat.into(),
            priority: rule.priority.into(),
            preview: 0.,
            chance: rule.chance,
        }
        .project();
        let key = (kind, request.scope as i32);
        let pending = self.calls.iter().any(|q| q.key == key);
        let Some(attempt) = self.state[seat].attempt(
            rule,
            self.voices[seat].team,
            self.team,
            pending,
            self.now,
            self.next.get(&key).copied().unwrap_or_default(),
        ) else {
            return;
        };
        let specific = about.map(|i| format!("{kind} {}", frame.planes[i].name));
        let Some(event) = self
            .bank
            .events
            .iter()
            .position(|name| name == specific.as_deref().unwrap_or(kind))
        else {
            return;
        };
        self.next.insert(key, attempt.next);
        self.seed = self.seed.wrapping_mul(1664525).wrapping_add(1013904223);
        if request.optional > 0. {
            let draw = RadioDraw {
                chance: rule.chance,
                draw: f64::from(self.seed) / 4294967296.,
            }
            .project();
            if draw.accepted <= 0. {
                return;
            }
        }
        self.calls.push(Request {
            seat,
            event,
            key,
            rank: request.rank,
            about,
            rule,
            until: attempt.deadline,
        });
    }

    fn collect(
        &mut self,
        f: &Snapshot,
        before: &[State],
        last: u32,
        conclude: bool,
        victory: bool,
    ) {
        let roster: [Option<_>; deck::helmet::CAPACITY] = std::array::from_fn(|i| {
            let pilot = f.arena.pilots().get(i)?;
            Some(
                RadioReply {
                    team: pilot.team.into(),
                    receiverTeam: self.team.into(),
                    health: pilot.health.into(),
                    previousHealth: before[i].health.into(),
                    seat: i as f64,
                    focus: f.focus as f64,
                    speaker: self.speaker.map_or(-1., |i| i as f64),
                }
                .project(),
            )
        });
        let ally = |except| pick(roster.iter().flatten().map(|e| e.preference), 0., except);
        let reply = ally(None);
        for (i, entry) in roster.iter().flatten().enumerate() {
            let state = self.state[i];
            let old = before[i];
            if let Some(k) = reply {
                if entry.down > 0. {
                    self.say(f, k, "down", Some(i));
                } else if entry.out > 0. {
                    self.say(f, k, "out", None);
                }
            }
            if entry.friendly <= 0. {
                continue;
            }
            let close = state.report(old, |kind| self.say(f, i, kind, None));
            if close && let Some(k) = ally(Some(i)) {
                self.say(f, k, "close", Some(i));
            }
        }
        for piece in f.arena.pieces() {
            let shot = SoundShot {
                id: piece.id.into(),
                seen: last.into(),
                missile: piece.missile.into(),
                owner: piece.owner as f64,
                focus: f.focus as f64,
                cockpit: 0.,
                hasInterior: 0.,
            }
            .project();
            if shot.launch > 0. {
                self.say(f, piece.owner, "launch", None);
            }
        }
        if conclude {
            self.calls.retain(|q| q.rule.final_report);
            if victory && let Some(k) = ally(reply).or(reply) {
                self.say(f, k, "won", None);
            }
        }
    }

    fn transmit(&mut self, level: f32) {
        let gain = level * deck::RADIO_GAIN;
        if let Some(i) = self.speaker {
            let track = &self.voices[i].sound;
            if track.pending() {
                track.present(gain, 0., false);
                return;
            }
            self.speaker = None;
        }
        let Some(index) = pick(self.calls.iter().map(|q| q.rank), -1., None) else {
            return;
        };
        let q = self.calls.remove(index);
        let v = &self.voices[q.seat];
        if let Some((start, duration)) = self.bank.voices[v.take].region(q.event) {
            self.speaker = Some(q.seat);
            v.sound.play_region(start, duration, gain);
        }
    }

    pub(super) fn update(&mut self, f: &Snapshot, side: u8, tuned: bool, listener: &Listener<'_>) {
        if self.voices.is_empty() || f.planes.len() != self.voices.len() {
            return;
        }
        let elapsed = f.arena.elapsed();
        let frame = SoundFrame {
            elapsed,
            previousElapsed: self.elapsed,
            finished: f.arena.winner().is_some().into(),
            wasFinished: self.winner.is_some().into(),
            health: 0.,
            tone: 0.,
        }
        .project();
        let cycle = RadioCycle {
            team: side.into(),
            previousTeam: self.team.into(),
            restart: frame.restart,
            requestCheck: (!self.started).into(),
            winner: f.arena.winner().map_or(-1., f64::from),
            previousWinner: self.winner.map_or(-1., f64::from),
            speakerHealth: self
                .speaker
                .map_or(1., |i| f.arena.pilots()[i].health.into()),
        }
        .project();
        if cycle.clearQueue > 0. {
            self.silence();
            self.team = side;
            self.shot = 0;
        }
        if cycle.interrupt > 0.
            && let Some(i) = self.speaker.take()
        {
            self.voices[i].sound.present(0., 0., false);
        }
        self.winner = f.arena.winner();
        self.now = listener.now;
        self.elapsed = elapsed;
        let mut old = [State::default(); deck::helmet::CAPACITY];
        old[..self.state.len()].copy_from_slice(&self.state);
        self.state.clear();
        self.state.extend(
            f.arena
                .pilots()
                .iter()
                .zip(&f.planes)
                .map(|(p, s)| State::read(p, s.terrain_alert)),
        );
        let last = self.shot;
        for piece in f.arena.pieces() {
            self.shot = self.shot.max(piece.id);
        }
        if !tuned || !listener.speech || listener.level <= 0. {
            if !tuned || cycle.check > 0. {
                self.started = false;
            }
            self.silence();
            return;
        }
        // A stale request must not block a fresh transition while another voice speaks.
        self.calls.retain(|q| q.relevant(&self.state, self.now));
        if cycle.check > 0. {
            self.started = true;
            for i in 0..self.voices.len() {
                if self.voices[i].named {
                    self.say(f, i, "check", None);
                }
            }
        }
        if cycle.collect > 0. {
            self.collect(
                f,
                &old[..self.state.len()],
                last,
                cycle.conclude > 0.,
                cycle.victory > 0.,
            );
        }
        self.transmit(listener.level);
    }
}

#[cfg(test)]
mod tests;
