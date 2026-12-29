//! A short pressure pulse, turbulent burn and delayed reflections. No sampled audio.
use super::RATE;
use std::f32::consts::TAU;

#[derive(Default)]
struct Noise {
    seed: u32,
    low: f32,
    body: f32,
    air: f32,
}

impl Noise {
    fn step(&mut self) -> [f32; 3] {
        self.seed = self.seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let white = self.seed as i32 as f32 / i32::MAX as f32;
        self.air += 0.66 * (white - self.air);
        self.body += 0.096 * (self.air - self.body);
        self.low += 0.014 * (self.body - self.low);
        [self.low, self.body - self.low, self.air - self.body]
    }
}

fn burst(t: f32, noise: &mut Noise) -> f32 {
    let [low, mid, high] = noise.step();
    let shock = (TAU * (42. * t + 5.8 * (1. - (-19. * t).exp()))).sin();
    let crack = high * (2.1 * (-42. * t).exp() + 0.21 * (-4.8 * t).exp());
    let mut fire = 0.;
    for (delay, weight) in [(0., 1.), (0.075, 0.45), (0.21, 0.32), (0.42, 0.12)] {
        let age = (t - delay).max(0.);
        fire += weight * (1. - (-170. * age).exp()) * (-4.6 * age).exp();
    }
    let boom = shock * (-11. * t).exp() + (8. * low + 2.6 * mid) * fire;
    (crack + boom + 4.2 * low * (-1.9 * t).exp()).tanh() * (t * 950.).min(1.)
}

pub(super) fn render() -> Vec<f32> {
    let mut noise = Noise::default();
    let mut dc = 0.;
    let mut pcm = vec![0.; RATE * 27 / 10];
    for i in 0..pcm.len() {
        let mut x = burst(i as f32 / RATE as f32, &mut noise);
        for (delay, gain) in [(4133, 0.24), (7253, -0.20), (12347, 0.16), (22751, 0.1)] {
            if i >= delay {
                x += pcm[i - delay] * gain;
            }
        }
        dc += 0.003 * (x - dc);
        let release = ((pcm.len() - 1 - i) as f32 / (RATE as f32 * 0.18)).min(1.);
        pcm[i] = (x - dc) * release;
    }
    pcm
}
