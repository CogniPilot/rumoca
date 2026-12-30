mod filter;
#[cfg(test)]
mod tests;

use super::{Emitter, clip::Clip};
use std::f32::consts::FRAC_PI_4;
use std::sync::{
    Arc,
    atomic::{AtomicBool, AtomicU32, Ordering},
};

#[derive(Default)]
pub(super) struct Signal {
    gain: AtomicU32,
    pan: AtomicU32,
    speed: AtomicU32,
    frequency: AtomicU32,
    event: AtomicU32,
    finished: AtomicU32,
    audible: AtomicBool,
    offset: AtomicU32,
    duration: AtomicU32,
}

impl Signal {
    pub fn audible(&self) -> bool {
        self.audible.load(Ordering::Acquire)
    }

    pub fn pending(&self) -> bool {
        self.event.load(Ordering::Acquire) != self.finished.load(Ordering::Acquire)
    }

    pub fn region(&self, offset: f32, duration: f32) {
        self.offset.store(offset.to_bits(), Ordering::Relaxed);
        self.duration.store(duration.to_bits(), Ordering::Relaxed);
    }

    pub fn frequency(&self, hz: f32) {
        self.frequency.store(hz.to_bits(), Ordering::Relaxed);
    }

    pub fn set(&self, gain: f32, pan: f32, speed: f32, trigger: bool) {
        self.speed.store(speed.to_bits(), Ordering::Relaxed);
        self.gain.store(gain.to_bits(), Ordering::Relaxed);
        self.pan.store(pan.to_bits(), Ordering::Relaxed);
        if trigger {
            self.event.fetch_add(1, Ordering::Release);
        }
    }
}

fn slew(seconds: f64, rate: f64) -> f32 {
    -(-1. / (seconds * rate)).exp_m1() as f32
}

struct Timing {
    gain: f32,
    release: f32,
    pan: f32,
    speed: f32,
    retire: u32,
}

impl Timing {
    fn new(rate: u32, once: bool) -> Self {
        let [gain, release, pan, speed, retire] = super::cues::envelope(
            0,
            [
                if once { "eventTime" } else { "loopTime" },
                "releaseTime",
                "panTime",
                "rateTime",
                "retireAfter",
            ],
        );
        let rate = f64::from(rate);
        Self {
            gain: slew(gain, rate),
            release: slew(release, rate),
            pan: slew(pan, rate),
            speed: slew(speed, rate),
            retire: (retire * rate).round() as u32,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Bus {
    Effects,
    Priority,
    Speech,
}

impl Bus {
    pub fn priority(speech: bool, mode: super::Mode) -> Self {
        if speech && mode != super::Mode::Loop {
            Self::Speech
        } else {
            Self::Priority
        }
    }
}

#[derive(Clone, Copy)]
pub(super) struct Settings {
    pub mode: super::Mode,
    pub bus: Bus,
    pub bandpass: bool,
    pub attack: f64,
}

impl From<Emitter> for Settings {
    fn from(s: Emitter) -> Self {
        Self {
            mode: s.mode,
            bus: if s.voice {
                Bus::priority(true, s.mode)
            } else {
                Bus::Effects
            },
            bandpass: s.bandpass > 0.,
            attack: s.attack,
        }
    }
}

pub(super) struct Voice {
    clip: Clip,
    bus: Bus,
    once: bool,
    event: u32,
    signal: Arc<Signal>,
    filter: filter::Filter,
    start: f64,
    quiet_frames: u32,
    attack_step: f32,
    envelope: f32,
    cursor: f64,
    end: f64,
    ratio: f32,
    step: f32,
    target_step: f32,
    gain: f32,
    target_gain: f32,
    pan: f32,
    target_pan: f32,
    timing: Timing,
}

impl Voice {
    pub fn new(clip: Clip, source: Settings, signal: Arc<Signal>, rate: u32, slot: usize) -> Self {
        let [phase, quality, full_band, filter_time] =
            super::cues::envelope(slot, ["phase", "filterQ", "fullBand", "filterTime"]);
        let once = source.mode != super::Mode::Loop;
        let start = phase * clip.samples.len() as f64;
        let cursor = if once {
            clip.samples.len() as f64
        } else {
            start
        };
        let timing = Timing::new(rate, once);
        Self {
            bus: source.bus,
            filter: filter::Filter::new(
                rate,
                source.bandpass,
                full_band as f32,
                quality as f32,
                filter_time,
            ),
            start,
            quiet_frames: timing.retire,
            attack_step: 1. / (source.attack as f32 * rate as f32).max(1.),
            envelope: 1.,
            ratio: clip.rate as f32 / rate as f32,
            once,
            signal,
            event: 0,
            end: clip.samples.len() as f64,
            clip,
            cursor,
            step: 0.,
            target_step: 0.,
            gain: 0.,
            target_gain: 0.,
            pan: 0.,
            target_pan: 0.,
            timing,
        }
    }

    // Only read controls at a buffer boundary. The callback never locks or allocates.
    fn begin(&mut self) -> bool {
        let event = self.signal.event.load(Ordering::Acquire);
        let read = |value: &AtomicU32| f32::from_bits(value.load(Ordering::Relaxed));
        let volume = read(&self.signal.gain);
        let restart = self.event != event;
        self.target_gain = volume;
        if volume > 0. {
            self.target_pan = read(&self.signal.pan);
            self.target_step = self.ratio * read(&self.signal.speed);
            self.filter.target(read(&self.signal.frequency));
            if self.quiet_frames >= self.timing.retire || (self.once && restart) {
                self.pan = 0.;
                self.step = self.ratio;
                self.gain = 0.;
                self.filter.restart();
            }
            self.quiet_frames = 0;
        }
        if restart {
            if self.once {
                let rate = self.clip.rate as f64;
                self.cursor = (f64::from(read(&self.signal.offset)) * rate).round();
                let duration = (f64::from(read(&self.signal.duration)) * rate).round();
                self.end = self.clip.samples.len() as f64;
                if duration > 0. {
                    self.end = self.end.min(self.cursor + duration);
                }
            } else {
                self.envelope = 0.;
            }
            self.event = event;
        }
        if self.bus == Bus::Speech && volume <= 0. {
            self.cursor = self.end;
            self.gain = 0.;
        }
        if self.once && self.cursor >= self.end && self.event != 0 && self.signal.pending() {
            self.signal.finished.store(self.event, Ordering::Release);
        }
        if self.bus != Bus::Speech {
            self.signal
                .audible
                .store(volume > 0. && self.cursor < self.end, Ordering::Release);
        }
        restart
    }

    fn sample(&mut self) -> f32 {
        let samples = &self.clip.samples;
        let i = self.cursor as usize;
        let next = samples
            .get(i + 1)
            .filter(|_| ((i + 1) as f64) < self.end)
            .copied()
            .unwrap_or_else(|| if self.once { 0. } else { samples[0] });
        let input = samples[i] + (next - samples[i]) * self.cursor.fract() as f32;
        self.step += (self.target_step - self.step) * self.timing.speed;
        self.cursor += f64::from(self.step);
        if self.cursor >= samples.len() as f64 && !self.once {
            self.cursor %= samples.len() as f64;
        }
        let value = self.filter.sample(input);
        self.envelope = (self.envelope + self.attack_step).min(1.);
        value * self.envelope
    }

    fn mix(&mut self, stereo: &mut [f32; 2]) {
        if self.cursor >= self.end {
            return;
        }
        let smoothing = if self.target_gain > 0. {
            self.timing.gain
        } else {
            if self.quiet_frames >= self.timing.retire {
                return;
            }
            self.quiet_frames += 1;
            if self.quiet_frames == self.timing.retire {
                self.cursor = if self.once { self.end } else { self.start };
                self.gain = 0.;
                return;
            }
            self.timing.release
        };
        self.gain += smoothing * (self.target_gain - self.gain);
        self.pan += self.timing.pan * (self.target_pan - self.pan);
        let (right, left) = ((self.pan + 1.) * FRAC_PI_4).sin_cos();
        let x = self.sample() * self.gain;
        stereo[0] += x * left;
        stereo[1] += x * right;
    }
}

/// One speaker for the entire session. Waiting recordings keep their original
/// cursor and are cancelled if their observation or radio channel goes quiet.
pub(super) struct Mixer {
    effects: Vec<Voice>,
    priority: Vec<Voice>,
    speech: Vec<Voice>,
    speaker: Option<usize>,
    remaining: u32,
    gap: u32,
    gain: f32,
    master: f32,
    target_master: f32,
    master_step: f32,
    duck: [(f32, f32); 2],
    priority_playing: bool,
}

impl Mixer {
    pub fn new(voices: Vec<Voice>, rate: u32) -> Self {
        let (effects, other): (Vec<_>, Vec<_>) =
            voices.into_iter().partition(|v| v.bus == Bus::Effects);
        let (priority, speech) = other.into_iter().partition(|v| v.bus == Bus::Priority);
        let curves = [false, true].map(super::cues::priority);
        let [master_time] = super::cues::envelope(0, ["masterTime"]);
        Self {
            effects,
            priority,
            speech,
            speaker: None,
            remaining: 0,
            gap: (curves[0][0] * rate as f32).round() as u32,
            gain: curves[0][1],
            master: 1.,
            target_master: 1.,
            master_step: slew(master_time, f64::from(rate)),
            duck: curves.map(|[_, gain, time]| (gain, 1. - (-1. / (time * rate as f32)).exp())),
            priority_playing: false,
        }
    }

    pub fn set_master(&mut self, target: f32) {
        self.target_master = target;
    }

    pub fn begin(&mut self) {
        for voice in self.effects.iter_mut().chain(&mut self.priority) {
            voice.begin();
        }
        self.priority_playing = self.priority.iter().any(|v| v.signal.audible());
        for (index, voice) in self.speech.iter_mut().enumerate() {
            let restart = voice.begin();
            if self.speaker == Some(index) && (restart || voice.cursor >= voice.end) {
                voice.signal.audible.store(false, Ordering::Release);
                self.speaker = None;
                self.remaining = self.gap;
            }
        }
        if self.speaker.is_none() && self.remaining == 0 {
            self.select();
        }
    }

    fn select(&mut self) {
        self.speaker = self.speech.iter().position(|v| v.cursor < v.end);
        if let Some(index) = self.speaker {
            let voice = &mut self.speech[index];
            voice.gain = 0.;
            voice.signal.audible.store(true, Ordering::Release);
        }
    }

    pub fn mix(&mut self, output: &mut [f32; 2]) {
        let mut stereo = [0.; 2];
        let mut background = [0.; 2];
        for voice in &mut self.effects {
            voice.mix(&mut background);
        }
        let ducked = self.priority_playing || self.speaker.is_some();
        let (target, step) = self.duck[usize::from(ducked)];
        self.gain += step * (target - self.gain);
        for (sample, effect) in stereo.iter_mut().zip(background) {
            *sample += self.gain * effect;
        }
        for voice in &mut self.priority {
            voice.mix(&mut stereo);
        }
        if let Some(index) = self.speaker {
            let voice = &mut self.speech[index];
            voice.mix(&mut stereo);
            if voice.cursor >= voice.end {
                voice.signal.audible.store(false, Ordering::Release);
                voice.signal.finished.store(voice.event, Ordering::Release);
                self.speaker = None;
                self.remaining = self.gap;
            }
        } else if self.remaining > 0 {
            self.remaining -= 1;
            if self.remaining == 0 {
                self.select();
            }
        }
        self.master += self.master_step * (self.target_master - self.master);
        for (sample, effect) in output.iter_mut().zip(stereo) {
            *sample += self.master * effect;
        }
    }
}
