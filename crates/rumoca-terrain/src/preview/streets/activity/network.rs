//! Train once per export from a repeatable stream of synthetic examples.
//! Modelica owns both network passes and the activity prior.
use crate::rules::{activity_neuron, activity_prior, activity_readout};
use std::sync::OnceLock;

#[derive(Clone, Copy)]
struct Neuron([f64; 7]);
impl Neuron {
    fn run(&self, features: [f64; 5], step: f64) -> (f64, Self) {
        let [a, b, c, d, e] = features;
        let [p, q, r, s, t, u, v] = self.0;
        let [signal, w1, w2, w3, w4, w5, bias, decoder] =
            activity_neuron::evaluate([a, b, c, d, e, p, q, r, s, t, u, v, step]);
        (signal, Self([w1, w2, w3, w4, w5, bias, decoder]))
    }
}

pub(super) struct Model {
    units: [Neuron; 4],
    bias: f64,
}
impl Model {
    pub(super) fn trained() -> &'static Self {
        static FIT: OnceLock<Model> = OnceLock::new();
        FIT.get_or_init(Self::train)
    }
    fn train() -> Self {
        let mut state = 22451_u32;
        let mut next = || {
            state = state.wrapping_mul(1664525).wrapping_add(1013904223);
            f64::from(state) / 4294967296.
        };
        let mut net = Self {
            units: std::array::from_fn(|_| Neuron(std::array::from_fn(|_| next() - 0.5))),
            bias: 0.,
        };
        let [_, count] = activity_prior::evaluate([0.; 5]);
        for i in 0..count as usize {
            let sample = [
                f64::from(next() < 0.5),
                next(),
                next(),
                next(),
                f64::from(next() < 0.5),
            ];
            let [prior, _] = activity_prior::evaluate(sample);
            let [_, step, bias] = net.output(sample, prior, i as f64);
            net.units = net.units.map(|unit| unit.run(sample, step).1);
            net.bias = bias;
        }
        net
    }
    fn output(&self, x: [f64; 5], target: f64, i: f64) -> [f64; 3] {
        let [a, b, c, d] = self.units.map(|unit| unit.run(x, 0.).0);
        activity_readout::evaluate([a, b, c, d, self.bias, target, i])
    }

    pub(super) fn occupancy(&self, [actor, main, built, grade]: [f64; 4]) -> [f32; 2] {
        [0., 1.].map(|day| self.output([actor, main, built, grade, day], 0., 0.)[0] as f32)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn trained_model_recovers_frontage_and_daylight_on_held_out_inputs() {
        let net = Model::trained();
        let open = net.occupancy([1., 0.0, 0.08, 0.1]);
        let busy = net.occupancy([1., 0.8, 0.92, 0.1]);
        let road = net.occupancy([0., 0.8, 0.92, 0.1]);
        assert!(busy[1] > open[1] + 0.25 && busy[1] > busy[0] + 0.28);
        assert!(road[0] > busy[0]);
        let mut error = 0.;
        for i in 0..100 {
            let x = [
                (i % 2) as f64,
                (i % 5) as f64 / 4.,
                (i % 7) as f64 / 6.,
                (i % 11) as f64 / 11.,
                ((i / 3) % 2) as f64,
            ];
            error += (activity_prior::evaluate(x)[0] - net.output(x, 0., 0.)[0]).abs();
        }
        assert!(error / 100. < 0.055);
    }
}
