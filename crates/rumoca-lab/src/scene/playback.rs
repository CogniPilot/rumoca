//! Sample two committed snapshots for display. Commands and discrete indicators
//! always keep the current sample. No presentation state is fed to the solver.
use super::math::unit;
use crate::deck;
use glam::{DQuat, DVec3};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

fn rotation(q: &[f64]) -> DQuat {
    unit(DQuat::from_xyzw(q[1], q[2], q[3], q[0]))
}

/// ENU position and scalar-first quaternion, optionally preceded by a carried
/// entity identifier. An entity replacing another in a slot starts at its own pose.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = samplePoses))]
pub fn sample_poses(
    from: &[f64],
    to: &[f64],
    fraction: f64,
    carried: bool,
) -> Result<Vec<f64>, String> {
    let id = usize::from(carried);
    let stride = 7 + id;
    if from.len() != to.len()
        || !to.len().is_multiple_of(stride)
        || !(0.0..=1.0).contains(&fraction)
    {
        return Err("Invalid pair of presentation poses".into());
    }
    let mut result = to.to_vec();
    for (a, b) in from
        .chunks_exact(stride)
        .zip(result.chunks_exact_mut(stride))
    {
        if carried && (a[0] != b[0] || b[0] == 0.) {
            continue;
        }
        let a = &a[id..];
        let b = &mut b[id..];
        let p = DVec3::from_slice(a).lerp(DVec3::from_slice(b), fraction);
        let q = rotation(&a[3..]).slerp(rotation(&b[3..]), fraction);
        b.copy_from_slice(&[p.x, p.y, p.z, q.w, q.x, q.y, q.z]);
    }
    Ok(result)
}

enum Scale {
    Linear,
    Heading,
    Bank,
}

impl Scale {
    fn signal(name: &str) -> Option<Self> {
        let ladder = &deck::PITCHLADDER;
        if name == ladder.bank {
            return Some(Self::Bank);
        }
        if name == deck::COMPASS.signal {
            return Some(Self::Heading);
        }
        let linear = [
            ladder.pitch,
            ladder.horizon,
            ladder.spacing,
            deck::VELOCITY.horizontal,
            deck::VELOCITY.vertical,
            deck::SPEEDSTRIP.signal,
            deck::HEIGHTSTRIP.signal,
            deck::MACHNUMBER.signal,
            deck::CLEARANCE.signal,
            deck::GUIDANCE.lateral,
            deck::GUIDANCE.vertical,
        ];
        if linear.contains(&name) {
            return Some(Self::Linear);
        }
        let tracks = deck::CONTACTS
            .iter()
            .map(|row| &row[..4])
            .chain(deck::TRAILS.iter().map(|row| &row[..]));
        for track in tracks {
            if name == track[3] {
                return Some(Self::Heading);
            }
            if name == track[1] || name == track[2] {
                return Some(Self::Linear);
            }
        }
        None
    }

    fn sample(&self, a: f64, b: f64, t: f64) -> f64 {
        let period = match self {
            Self::Linear => return a + (b - a) * t,
            Self::Heading => 360.,
            Self::Bank => std::f64::consts::TAU,
        };
        let half = 0.5 * period;
        let delta = (b - a + half).rem_euclid(period) - half;
        let offset = if matches!(self, Self::Bank) { half } else { 0. };
        (a + t * delta + offset).rem_euclid(period) - offset
    }
}

/// Bind only the continuous readouts declared by the selected cockpit.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct FlightReadouts {
    count: usize,
    slots: Vec<(usize, Scale)>,
}

impl FlightReadouts {
    pub fn new(names: &[String]) -> Self {
        Self {
            count: names.len(),
            slots: names
                .iter()
                .enumerate()
                .filter_map(|(i, name)| Some((i, Scale::signal(name)?)))
                .collect(),
        }
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl FlightReadouts {
    #[cfg(target_arch = "wasm32")]
    #[wasm_bindgen(constructor)]
    pub fn open(names: JsValue) -> Result<Self, JsValue> {
        let names: Vec<String> = serde_wasm_bindgen::from_value(names)?;
        Ok(Self::new(&names))
    }

    pub fn sample(&self, from: &[f64], to: &[f64], t: f64) -> Result<Vec<f64>, String> {
        if from.len() != self.count || to.len() != self.count || !(0.0..=1.0).contains(&t) {
            return Err("Invalid pair of instrument readings".into());
        }
        let mut sample = to.to_vec();
        for (i, scale) in &self.slots {
            sample[*i] = scale.sample(from[*i], to[*i], t);
        }
        Ok(sample)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::f64::consts::{FRAC_1_SQRT_2, FRAC_PI_2};

    #[test]
    fn flight_uses_short_arc_for_scalar_first_quaternions_and_keeps_double_precision() {
        let a = [25_000., 0., 12_000., 1., 0., 0., 0.];
        // The negative quaternion describes the same 90° rotation about ENU up.
        let b = [
            25_000.002,
            10.,
            12_200.,
            -FRAC_1_SQRT_2,
            0.,
            0.,
            -FRAC_1_SQRT_2,
        ];
        let sample = sample_poses(&a, &b, 0.5, false).unwrap();
        assert!((sample[0] - 25_000.001).abs() < 1e-9);
        assert_eq!(sample[1..3], [5., 12_100.]);
        let east = rotation(&sample[3..]) * DVec3::X;
        assert!((east - DVec3::new(FRAC_1_SQRT_2, FRAC_1_SQRT_2, 0.)).length() < 1e-12);
        assert!(sample_poses(&a, &b, 1.01, false).is_err());
        assert!(sample_poses(&a, &b[..6], 0.5, false).is_err());
    }

    #[test]
    fn mounted_entities_only_blend_between_identical_slots() {
        let a = [
            2., 8., 0., 0., 1., 0., 0., 0., 3., 0., 0., 0., 1., 0., 0., 0.,
        ];
        let b = [
            2., 10., 0., 0., 1., 0., 0., 0., 4., 12., 0., 0., 1., 0., 0., 0.,
        ];
        let sample = sample_poses(&a, &b, 0.25, true).unwrap();
        assert_eq!(sample[0..2], [2., 8.5]);
        assert_eq!(sample[8..], b[8..]);
        assert!(sample_poses(&a, &b, 0.5, false).is_err());
    }

    #[test]
    fn matching_deck_readouts_wrap_angles_and_hold_discrete_controls() {
        let keys = [
            "hudHeading",
            "hudBank",
            "altitudeMSL",
            "match.1.heading",
            "match.1.east",
            "match.1.selected",
            "match.rounds",
            "crashTime",
        ];
        let readouts = FlightReadouts::new(&keys.map(str::to_owned));
        let a = [359., 1.5 * FRAC_PI_2, 400., 1., -5., 0., 500., -1.];
        let b = [1., -1.5 * FRAC_PI_2, 410., 359., 5., 1., 496., 10.];
        let sample = readouts.sample(&a, &b, 0.5).unwrap();
        assert_eq!(sample[0], 0.);
        assert_eq!(sample[1].abs(), std::f64::consts::PI);
        assert_eq!(sample[2..], [405., 0., 0., 1., 496., 10.]);
        assert!(readouts.sample(&a, &b[..5], 0.5).is_err());
    }
}
