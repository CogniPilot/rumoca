//! Per-observation Rumoca.Audio controls. The native mixer owns sample-rate
//! attack and filtering, while the browser asks CueMix for its timed envelope.
use super::{Emitter, Mode};

audio_kernel!(cue_gate);
audio_kernel!(cue_transition);
audio_kernel!(listener_projection);
audio_kernel!(cue_mix);
audio_kernel!(cue_envelope);

pub(super) fn envelope<const N: usize>(slot: usize, names: [&str; N]) -> [f64; N] {
    cue_envelope::sample([("slot", slot as f64), ("ducked", 0.)], names)
        .expect("CueEnvelope playback parameters")
}

pub(super) fn priority(ducked: bool) -> [f32; 3] {
    cue_envelope::sample(
        [("slot", 0.), ("ducked", f64::from(ducked))],
        ["speechGap", "duckGain", "duckTime"],
    )
    .expect("CueEnvelope speaker timing")
    .map(|x| x as f32)
}

#[derive(Default)]
pub(super) struct History {
    trigger: Option<f64>,
    gate_open: Option<bool>,
}

pub(super) struct Cue {
    pub magnitude: f64,
    pub audible: bool,
    pub fire: bool,
    pub opened: bool,
}

impl History {
    pub fn observe(
        &mut self,
        mode: Mode,
        reading: f64,
        gate: f64,
        mute: f64,
        enabled: bool,
    ) -> Option<Cue> {
        let rising = f64::from(mode == Mode::Rising);
        let [magnitude, open, trigger, audible] = cue_gate::sample(
            [
                ("reading", reading),
                ("gate", gate),
                ("muteAfter", mute),
                ("enabled", f64::from(enabled)),
                ("once", f64::from(mode == Mode::Once)),
                ("rising", rising),
            ],
            ["magnitude", "gateOpen", "trigger", "audible"],
        )?;
        let [fire, opened] = cue_transition::sample(
            [
                ("trigger", trigger),
                ("previous", self.trigger.unwrap_or_default()),
                ("observed", f64::from(self.trigger.is_some())),
                ("rising", rising),
                ("gateOpen", open),
                ("wasClosed", f64::from(self.gate_open == Some(false))),
            ],
            ["fire", "opened"],
        )?;
        self.trigger = Some(trigger);
        self.gate_open = Some(open > 0.);
        Some(Cue {
            magnitude,
            audible: audible > 0.,
            fire: fire > 0.,
            opened: opened > 0.,
        })
    }
}

/// Return distance and stereo balance for the mixer's listener-relative displacement.
pub fn listener_projection(offset: [f32; 3], right: [f32; 3]) -> (f32, f32) {
    let [dx, dy, dz] = offset.map(f64::from);
    let [x, y, z] = right.map(f64::from);
    let [distance, balance] = listener_projection::sample(
        [
            ("dx", dx),
            ("dy", dy),
            ("dz", dz),
            ("rightX", x),
            ("rightY", y),
            ("rightZ", z),
        ],
        ["distance", "balance"],
    )
    .unwrap_or([f64::INFINITY, 0.]);
    (distance as f32, balance as f32)
}

#[derive(Default)]
pub(super) struct Mix {
    pub gain: f32,
    pub pan: f32,
    pub speed: f32,
    pub frequency: f32,
}

struct Source {
    reference: f64,
    range: f64,
    propagate: bool,
    cabin_radius: f64,
    cabin_gain: f64,
    cabin_cutoff: f64,
    bandpass: f64,
}

impl Source {
    fn mix(&self, distance: f64, balance: f32, opening: f64, [rate, level]: [f64; 2]) -> Mix {
        if !distance.is_finite() || !balance.is_finite() {
            return Mix::default();
        }
        let [gain, pan, speed, frequency] = cue_mix::sample(
            [
                ("distance", distance),
                ("balance", balance.into()),
                ("referenceDistance", self.reference),
                ("maxDistance", self.range),
                ("propagate", f64::from(self.propagate)),
                ("cabinRadius", self.cabin_radius),
                ("cabinGain", self.cabin_gain),
                ("cabinCutoff", self.cabin_cutoff),
                ("opening", opening),
                ("elapsed", -1.),
                ("attack", 0.),
                ("level", level),
                ("rate", rate),
                ("bandpass", self.bandpass),
                ("submerged", 0.),
            ],
            ["gain", "pan", "speed", "frequency"],
        )
        .unwrap_or([0., 0., 1., 0.]);
        Mix {
            gain: gain as f32,
            pan: pan as f32,
            speed: speed as f32,
            frequency: frequency as f32,
        }
    }
}

pub(super) fn mix(emitter: &Emitter, cue: &Cue, distance: f64, balance: f32, opening: f64) -> Mix {
    let source = Source {
        reference: emitter.reference_distance,
        range: emitter.max_distance,
        propagate: emitter.propagate,
        cabin_radius: emitter.cabin_radius,
        cabin_gain: emitter.cabin_gain,
        cabin_cutoff: emitter.cabin_cutoff,
        bandpass: emitter.bandpass,
    };
    let [rate, gain] = emitter.playback(cue.magnitude);
    let level = if cue.audible { gain } else { 0. };
    source.mix(distance, balance, opening, [rate, level])
}

/// Spatial event clips use the same pressure falloff as propagating telemetry cues.
pub fn event_gains(
    offset: [f32; 3],
    right: [f32; 3],
    volume: f32,
    reference: f32,
    range: f32,
) -> (f32, f32) {
    let (distance, balance) = listener_projection(offset, right);
    let source = Source {
        reference: reference.max(0.1).into(),
        range: range.into(),
        propagate: true,
        cabin_radius: 0.,
        cabin_gain: 1.,
        cabin_cutoff: 0.,
        bandpass: 0.,
    };
    let mix = source.mix(distance.into(), balance, 0., [1., volume.into()]);
    (mix.gain, if mix.gain > 0. { mix.pan } else { 0. })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_held_rising_level_is_consumed_on_attach_and_during_mute() {
        let mut history = History::default();
        let mut play = |value, enabled| {
            let cue = history
                .observe(Mode::Rising, value, 1., -1., enabled)
                .unwrap();
            cue.audible && cue.fire
        };
        assert!(!play(0.09, true));
        assert!(!play(1.2, true));
        assert!(play(2., true));
        assert!(!play(0., true));
        assert!(!play(0.09, false));
        assert!(!play(0.09, true));
        assert!(!play(0., true));
        assert!(play(0.09, true));
    }

    #[test]
    fn cabin_and_pressure_are_applied_to_the_interpolated_drive() {
        assert_eq!(envelope(0, ["filterQ", "masterTime"]), [0.65, 0.012]);
        assert_eq!(priority(false), [0.22, 1., 0.22]);
        assert_eq!(priority(true), [0.22, 0.2, 0.035]);
        let source = Emitter {
            clip: "audio/test.wav",
            output: "drive",
            gate: "on",
            mute_after: "impact",
            mode: Mode::Loop,
            voice: false,
            curve: &[[0., 0.5, 0.6], [2., 1.5, 1.]],
            propagate: true,
            reference_distance: 3.,
            max_distance: 16.,
            bandpass: 0.,
            attack: 0.5,
            cabin_radius: 2.,
            cabin_gain: 0.5,
            cabin_cutoff: 2000.,
            cabin_open: "door",
        };
        let mut history = History::default();
        let mut sample = |gate, mute| history.observe(source.mode, -1., gate, mute, true).unwrap();
        assert!(!sample(0., -1.).audible);
        let cue = sample(1., -1.);
        assert!(cue.opened);
        let result = mix(&source, &cue, 3., 1., 0.);
        assert_eq!(
            (result.pan, result.frequency, result.speed),
            (0.5, 6000., 1.)
        );
        assert_eq!(mix(&source, &cue, 1., 0., 0.).frequency, 2000.);
        assert_eq!(mix(&source, &cue, 1., 0., 1.).frequency, 18000.);
        let rumble = Emitter {
            bandpass: 95.,
            ..source
        };
        assert_eq!(mix(&rumble, &cue, 1., 0., 0.5).frequency, 95.);
        assert!((result.gain - 0.6 / 2_f32.sqrt()).abs() < 1e-6);
        assert!((mix(&source, &cue, 3., 1., 1.).gain - 0.8 / 2_f32.sqrt()).abs() < 1e-6);
        assert_eq!(mix(&source, &sample(1., 0.), 3., 1., 1.).gain, 0.);
        let right = [1., 0., 0.];
        let (gain, pan) = event_gains([-3., 0., 0.], right, 1., 3., 16.);
        assert_eq!(pan, -1.);
        assert!((gain - 1. / 2_f32.sqrt()).abs() < 1e-6);
        assert_eq!(event_gains([0., 0., 17.], right, 1., 3., 16.), (0., 0.));
    }
}
