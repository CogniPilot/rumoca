//! Render the Web Audio biquad at the device sample rate. Preserve delay
//! memory as the Modelica cutoff changes with the listener and canopy.
use std::f32::consts::TAU;

const QUANTUM: u8 = 16;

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
    fn tune(&mut self, normalized: f32, bandpass: bool, quality: f32) {
        if normalized >= 0.5 {
            *self = Self {
                b: if bandpass { 0. } else { 1. },
                ..Self::default()
            };
            return;
        }
        let (sin, cos) = (TAU * normalized).sin_cos();
        let alpha = sin / (2. * quality);
        self.b = if bandpass { alpha } else { 0.5 * (1. - cos) } / (1. + alpha);
        self.b1 = if bandpass { 0. } else { 2. * self.b };
        self.b2 = if bandpass { -self.b } else { self.b };
        self.a1 = -2. * cos / (1. + alpha);
        self.a2 = (1. - alpha) / (1. + alpha);
    }

    fn sample(&mut self, input: f32) -> f32 {
        let y = self.b * input + self.z1;
        self.z1 = self.z2 + self.b1 * input - self.a1 * y;
        self.z2 = self.b2 * input - self.a2 * y;
        y
    }
}

pub(super) struct Filter {
    biquad: Biquad,
    bandpass: bool,
    quality: f32,
    rate: f32,
    initial: f32,
    hz: f32,
    target: f32,
    slew: f32,
    remaining: u8,
}

impl Filter {
    pub fn new(rate: u32, bandpass: bool, hz: f32, q: f32, seconds: f64) -> Self {
        // BiquadFilterNode takes Q in dB for low-pass and linear units for band-pass.
        let quality = if bandpass { q } else { 10_f32.powf(q / 20.) };
        let mut biquad = Biquad::default();
        biquad.tune(hz / rate as f32, bandpass, quality);
        Self {
            biquad,
            bandpass,
            quality,
            rate: rate as f32,
            initial: hz,
            hz,
            target: hz,
            slew: super::slew(seconds, f64::from(rate) / f64::from(QUANTUM)),
            remaining: 0,
        }
    }

    pub fn restart(&mut self) {
        self.hz = self.initial;
        self.remaining = 0;
        self.biquad = Biquad::default();
        self.biquad
            .tune(self.hz / self.rate, self.bandpass, self.quality);
    }

    pub fn target(&mut self, frequency: f32) {
        if frequency > 0. {
            self.target = frequency;
        }
    }

    pub fn sample(&mut self, input: f32) -> f32 {
        if self.hz != self.target && self.remaining == 0 {
            let next = self.hz + self.slew * (self.target - self.hz);
            self.hz = if next == self.hz { self.target } else { next };
            self.biquad
                .tune(self.hz / self.rate, self.bandpass, self.quality);
            self.remaining = QUANTUM;
        }
        self.remaining = self.remaining.saturating_sub(1);
        self.biquad.sample(input)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn response(bandpass: bool, cutoff: f32, frequency: f32) -> f32 {
        let mut filter = Filter::new(48_000, bandpass, 18000., 0.65, 0.08);
        filter.target(cutoff);
        for _ in 0..96_000 {
            filter.sample(0.);
        }
        let mut energy = 0.;
        for i in 0..48_000 {
            let input = (TAU * frequency * i as f32 / 48_000.).sin();
            energy += filter.sample(input).powi(2);
        }
        (energy / 24_000.).sqrt()
    }

    #[test]
    fn cabin_and_rumble_match_web_audio_frequency_responses() {
        // Chromium OfflineAudioContext, getFrequencyResponse at 48 kHz.
        let half_open = (18000_f32 * 1320.).sqrt();
        assert!((response(false, half_open, half_open) - 1.077705).abs() < 0.001);
        assert!((response(false, half_open, 9000.) - 0.276464).abs() < 0.001);
        assert!((response(true, 95., 190.) - 0.715978).abs() < 0.003);
    }
}
