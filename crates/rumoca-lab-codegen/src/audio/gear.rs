//! Synthetic hydraulic motor, fluid hiss and a two-stage mechanical latch.
use super::RATE;
use std::f32::consts::TAU;

#[derive(Default)]
struct Flow {
    seed: u32,
    slow: f32,
    fast: f32,
}

impl Flow {
    fn sample(&mut self) -> (f32, f32) {
        self.seed = self.seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let random = self.seed as i32 as f32 / i32::MAX as f32;
        self.fast += 0.32 * (random - self.fast);
        self.slow += 0.027 * (self.fast - self.slow);
        (self.slow, self.fast - self.slow)
    }
}

pub(super) fn hydraulic_pump() -> Vec<f32> {
    let mut flow = Flow::default();
    let mut phase = 0.;
    let fade = RATE / 10;
    let count = 3 * RATE;
    let mut samples = Vec::with_capacity(count + fade);
    for i in 0..count + fade {
        let t = i as f32 / RATE as f32;
        let (low, hiss) = flow.sample();
        phase += TAU * (119. + 2.4 * (TAU * 1.8 * t).sin() + 3.8 * low) / RATE as f32;
        let motor = 0.18 * phase.sin() + 0.22 * (3. * phase).sin() + 0.08 * (9. * phase).sin();
        let pressure = 0.93 + 0.07 * (TAU * 7.5 * t).sin();
        samples.push(pressure * (motor + 1.4 * low + 0.47 * hiss));
    }
    for i in 0..fade {
        let weight = 0.5 - 0.5 * (TAU * 0.5 * i as f32 / fade as f32).cos();
        samples[i] = weight * samples[i] + (1. - weight) * samples[i + count];
    }
    samples.truncate(count);
    samples
}

pub(super) fn lock() -> Vec<f32> {
    let mut flow = Flow::default();
    (0..RATE * 7 / 10)
        .map(|i| {
            let t = i as f32 / RATE as f32;
            let (low, hiss) = flow.sample();
            let contact = |s: f32| {
                if s < 0. {
                    return 0.;
                }
                let clack = (1.2 * hiss + 0.31 * (TAU * 913. * s).sin()) * (-76. * s).exp();
                let latch = 0.28 * (TAU * 346. * s).sin() * (-31. * s).exp();
                let body = (TAU * (86. * s + 0.51 * (1. - (-37. * s).exp()))).sin();
                clack + latch + (0.63 * body + 1.7 * low) * (-13. * s).exp()
            };
            0.57 * contact(t) + contact(t - 0.085) + 0.21 * contact(t - 0.15)
        })
        .collect()
}
