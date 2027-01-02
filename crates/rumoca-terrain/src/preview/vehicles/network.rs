//! Arrange surveyed patches and a repeatable stream of procedural training data
//! for the Modelica neuron, binary output layer and weight-update kernels.
use crate::rules::{
    vehicle_initial as initial, vehicle_patch as grid, vehicle_training as training,
    vehicle_training_scene as scene, vehicle_weight as weight,
};
use std::sync::OnceLock;

// SPEC_0021: Exception - only compiler-generated Rust is included; template complexity is governed at its emitter.
#[allow(
    dead_code,
    unexpected_cfgs,
    non_snake_case,
    clippy::all,
    clippy::too_many_lines,
    clippy::excessive_nesting
)]
mod unit {
    include!(concat!(env!("OUT_DIR"), "/vehicle_net.rs"));
}
// SPEC_0021: Exception - only compiler-generated Rust is included; template complexity is governed at its emitter.
#[allow(
    dead_code,
    unexpected_cfgs,
    non_snake_case,
    clippy::all,
    clippy::too_many_lines,
    clippy::excessive_nesting
)]
mod output {
    include!(concat!(env!("OUT_DIR"), "/vehicle_probability.rs"));
}

const N: usize = 63;
const HIDDEN: usize = 10;
type Patch = [f64; N];

pub(super) fn patch(mut sample: impl FnMut(f32, f32) -> f64, background: Option<f64>) -> Patch {
    static GRID: OnceLock<[[f32; 2]; N]> = OnceLock::new();
    let coords = GRID.get_or_init(|| {
        std::array::from_fn(|i| {
            let [u, v, _] = grid::evaluate([(i % 7) as f64, (i / 7) as f64, 0., 0., 0.]);
            [u as f32, v as f32]
        })
    });
    coords.map(|[u, v]| {
        grid::evaluate([
            0.,
            0.,
            sample(u, v),
            f64::from(background.is_some()),
            background.unwrap_or_default(),
        ])[2]
    })
}

struct Unit {
    weights: Patch,
    bias: f64,
    decoder: f64,
}

impl Unit {
    fn sample(&self, x: &Patch, step: f64) -> [f64; 3] {
        let mut p = [0.; unit::P_LEN];
        p[..N].copy_from_slice(x);
        p[N..2 * N].copy_from_slice(&self.weights);
        p[2 * N..].copy_from_slice(&[self.bias, self.decoder, step]);
        let mut y = [0.; unit::Y_LEN];
        unit::refresh_algebraics(0., &mut y, &p).expect("ParkedVehicle.Sample");
        y
    }
    fn update(&mut self, x: &Patch, step: f64) {
        let [_, delta, next] = self.sample(x, step);
        for (w, &v) in self.weights.iter_mut().zip(x) {
            *w = weight::evaluate([*w, delta, v])[0];
        }
        self.bias = weight::evaluate([self.bias, delta, 1.])[0];
        self.decoder = next;
    }
}

pub(super) struct Classifier {
    units: [Unit; HIDDEN],
    offset: f64,
}

impl Classifier {
    fn forward(&self, x: &Patch, target: f64, iteration: f64) -> [f64; 3] {
        let mut p = [0.; output::P_LEN];
        for (i, u) in self.units.iter().enumerate() {
            p[i] = u.sample(x, 0.)[0];
            p[HIDDEN + i] = u.decoder;
        }
        p[2 * HIDDEN..].copy_from_slice(&[self.offset, target, iteration]);
        let mut y = [0.; output::Y_LEN];
        output::refresh_algebraics(0., &mut y, &p).expect("ParkedVehicle.Probability");
        y
    }

    pub(super) fn score(&self, x: &Patch) -> f32 {
        self.forward(x, 0., 0.)[0] as f32
    }

    pub(super) fn train() -> Self {
        let mut state = 412039_u32;
        let mut rnd = || {
            state = state.wrapping_mul(1664525).wrapping_add(1013904223);
            (state >> 8) as f64 / 16_777_216.
        };
        let mut model = Self {
            units: std::array::from_fn(|_| Unit {
                weights: std::array::from_fn(|_| initial::evaluate([0., rnd()])[2]),
                bias: 0.,
                decoder: 0.,
            }),
            offset: 0.,
        };
        for u in &mut model.units {
            u.decoder = initial::evaluate([0., rnd()])[3];
        }
        let [episodes, ..] = initial::evaluate([0., 0.]);
        for i in 0..episodes as usize {
            let target = initial::evaluate([i as f64, 0.])[1];
            let x = synthetic(target, &mut rnd);
            let [_, step, next] = model.forward(&x, target, i as f64);
            model.offset = next;
            for u in &mut model.units {
                u.update(&x, step);
            }
        }
        model
    }
}

// Consume draws only when requested by the procedural scene. In particular
// a light bus needs no extra draw to choose between dark and light paint.
fn synthetic(target: f64, rnd: &mut impl FnMut() -> f64) -> Patch {
    let mut draws = [0.; 11];
    draws[0] = rnd();
    draws[2] = rnd();
    if scene::evaluate(draws)[0] == 0. {
        draws[1] = rnd();
    }
    draws[3..].fill_with(&mut *rnd);
    let mut p = [0.; 15];
    p[0] = target;
    p[1..11].copy_from_slice(&scene::evaluate(draws));
    patch(
        |u, v| {
            p[11] = u.into();
            p[12] = v.into();
            p[14] = rnd();
            let [value, randomize] = training::evaluate(p);
            if randomize > 0. {
                p[13] = p[14];
                p[14] = rnd();
                training::evaluate(p)[0]
            } else {
                value
            }
        },
        None,
    )
}
#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scores_unseen_roof_and_window_profiles_above_paint_and_a_blank_lot() {
        let net = Classifier::train();
        let car = patch(
            |u, v| {
                if (u - 0.14 * v).abs() > 0.48 || v.abs() > 0.54 {
                    118.
                } else if (v + 0.03).abs() > 0.24 && v.abs() < 0.39 {
                    61.
                } else {
                    205.
                }
            },
            None,
        );
        let stripe = patch(
            |u, v| {
                if (u - v * 0.13).abs() < 0.14 {
                    220.
                } else {
                    108.
                }
            },
            None,
        );
        assert!(net.score(&car) > 0.8);
        assert!(net.score(&stripe) < 0.2);
        assert!(net.score(&patch(|_, _| 128., None)) < 0.2);
    }
}
