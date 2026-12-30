use super::{Emitter, clip::Clip};
use std::f32::consts::{FRAC_PI_4, TAU};
use std::sync::{
    Arc,
    atomic::{AtomicBool, AtomicU32, Ordering},
};

#[derive(Default)]
pub(super) struct Signal {
    gain: AtomicU32,
    pan: AtomicU32,
    speed: AtomicU32,
    cabin: AtomicU32,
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

    pub fn cabin(&self, mix: f32) {
        self.cabin.store(mix.to_bits(), Ordering::Relaxed);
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

#[derive(Default)]
struct Biquad {
    b: f32,
    b1: f32,
    b2: f32,
    a1: f32,
    a2: f32,
    z1: f32,
    z2: f32,
}

impl Biquad {
    fn new(hz: f32, rate: f32, lowpass: bool, quality: f32) -> Option<Self> {
        if hz <= 0. || hz >= 0.5 * rate {
            return None;
        }
        let (sin, cos) = (TAU * hz / rate).sin_cos();
        let alpha = sin / (2. * quality);
        let b = if lowpass { 0.5 * (1. - cos) } else { alpha } / (1. + alpha);
        Some(Self {
            b,
            b1: if lowpass { 2. * b } else { 0. },
            b2: if lowpass { b } else { -b },
            a1: -2. * cos / (1. + alpha),
            a2: (1. - alpha) / (1. + alpha),
            ..Self::default()
        })
    }

    fn sample(&mut self, input: f32) -> f32 {
        let y = self.b * input + self.z1;
        self.z1 = self.z2 + self.b1 * input - self.a1 * y;
        self.z2 = self.b2 * input - self.a2 * y;
        y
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
    pub bandpass: f64,
    pub cabin_cutoff: f64,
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
            bandpass: s.bandpass,
            cabin_cutoff: s.cabin_cutoff,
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
    filter: Option<Biquad>,
    cabin_filter: Option<Biquad>,
    cabin: f32,
    cabin_target: f32,
    attack_step: f32,
    envelope: f32,
    cursor: f64,
    end: f64,
    ratio: f32,
    step: f32,
    target_step: f32,
    levels: [f32; 2],
    targets: [f32; 2],
    slew: f32,
}

impl Voice {
    pub fn new(clip: Clip, source: Settings, signal: Arc<Signal>, rate: u32) -> Self {
        let cursor = if source.mode != super::Mode::Loop {
            clip.samples.len() as f64
        } else {
            0.
        };
        let [quality, master_time] = super::cues::envelope();
        Self {
            bus: source.bus,
            filter: Biquad::new(source.bandpass as f32, rate as f32, false, quality),
            cabin_filter: Biquad::new(source.cabin_cutoff as f32, rate as f32, true, quality),
            cabin: 0.,
            cabin_target: 0.,
            attack_step: 1. / (source.attack as f32 * rate as f32).max(1.),
            envelope: 1.,
            ratio: clip.rate as f32 / rate as f32,
            once: source.mode != super::Mode::Loop,
            signal,
            event: 0,
            end: clip.samples.len() as f64,
            clip,
            cursor,
            step: 0.,
            target_step: 0.,
            levels: [0.; 2],
            targets: [0.; 2],
            slew: 1. - (-1. / (master_time * rate as f32)).exp(),
        }
    }

    // Only read controls at a buffer boundary. The callback never locks or allocates.
    fn begin(&mut self) -> bool {
        let event = self.signal.event.load(Ordering::Acquire);
        let read = |value: &AtomicU32| f32::from_bits(value.load(Ordering::Relaxed));
        let volume = read(&self.signal.gain);
        let pan = read(&self.signal.pan);
        let (right, left) = ((pan + 1.) * FRAC_PI_4).sin_cos();
        self.targets = [volume * left, volume * right];
        self.target_step = self.ratio * read(&self.signal.speed);
        self.cabin_target = read(&self.signal.cabin);
        let restart = self.event != event;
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
            self.levels = [0.; 2];
        }
        if self.once && self.cursor >= self.end && self.event != 0 && self.signal.pending() {
            self.signal.finished.store(self.event, Ordering::Release);
        }
        if self.bus != Bus::Speech {
            self.signal
                .audible
                .store(volume > 0. && self.cursor < self.end, Ordering::Release);
        }
        if self.step == 0. {
            self.step = self.target_step;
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
        self.step += (self.target_step - self.step) * (self.slew * 0.25);
        self.cursor += f64::from(self.step);
        if self.cursor >= samples.len() as f64 && !self.once {
            self.cursor %= samples.len() as f64;
        }
        let mut value = self.filter.as_mut().map_or(input, |f| f.sample(input));
        if let Some(f) = &mut self.cabin_filter {
            self.cabin += self.slew * (self.cabin_target - self.cabin);
            value += self.cabin * (f.sample(input) - value);
        }
        self.envelope = (self.envelope + self.attack_step).min(1.);
        value * self.envelope
    }

    fn mix(&mut self, stereo: &mut [f32; 2]) {
        if self.cursor >= self.end {
            return;
        }
        if self.targets == [0.; 2] && self.levels.iter().all(|v| *v < 0.00001) {
            if self.once {
                self.cursor = self.clip.samples.len() as f64;
            }
            return;
        }
        let x = self.sample();
        for (i, channel) in stereo.iter_mut().enumerate() {
            self.levels[i] += self.slew * (self.targets[i] - self.levels[i]);
            *channel += x * self.levels[i];
        }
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
    duck: [(f32, f32); 2],
    priority_playing: bool,
}

impl Mixer {
    pub fn new(voices: Vec<Voice>, rate: u32) -> Self {
        let (effects, other): (Vec<_>, Vec<_>) =
            voices.into_iter().partition(|v| v.bus == Bus::Effects);
        let (priority, speech) = other.into_iter().partition(|v| v.bus == Bus::Priority);
        let curves = [false, true].map(super::cues::priority);
        Self {
            effects,
            priority,
            speech,
            speaker: None,
            remaining: 0,
            gap: (curves[0][0] * rate as f32).round() as u32,
            gain: curves[0][1],
            duck: curves.map(|[_, gain, time]| (gain, 1. - (-1. / (time * rate as f32)).exp())),
            priority_playing: false,
        }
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
            voice.levels = [0.; 2];
            voice.signal.audible.store(true, Ordering::Release);
        }
    }

    pub fn mix(&mut self, stereo: &mut [f32; 2]) {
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
            voice.mix(stereo);
        }
        if let Some(index) = self.speaker {
            let voice = &mut self.speech[index];
            voice.mix(stereo);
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
    }
}
