//! Search both sides of the surveyed street axis. The inboard samples estimate
//! the pavement under a candidate even where a driveway or tree breaks the curb.
use super::{Classifier, Survey, Vehicle, evidence, network, paint, pavement, sampling};
use crate::rules::{vehicle_contrast as contrast, vehicle_curb as curb, vehicle_road as road};
use glam::{Vec2, Vec3};

type Road = (Vec2, Vec2, f32);

pub(super) fn beside_road(p: Vec2, roads: &[Road], exclude_axis: Option<Vec2>) -> bool {
    roads.iter().any(|&(a, b, w)| {
        let d = b - a;
        let t = ((p - a).dot(d) / d.length_squared()).clamp(0., 1.);
        let alignment = exclude_axis.map_or(0., |axis| axis.dot(d.normalize()));
        road::evaluate([
            p.distance_squared(a + t * d).into(),
            w.into(),
            alignment.into(),
            exclude_axis.is_some().into(),
            d.length().into(),
        ])[0]
            > 0.
    })
}

pub(super) fn scan(survey: &Survey, net: &Classifier, roads: &[Road], hits: &mut Vec<Vehicle>) {
    for &(a, b, w) in roads {
        let axis = (b - a).normalize();
        let length = a.distance(b);
        let steps = road::evaluate([0., w.into(), 0., 1., length.into()])[1] as usize;
        for j in 0..steps {
            let p = a.lerp(b, (j as f32 + 0.5) / steps as f32);
            for side in [-1., 1.] {
                hits.extend(
                    shoulder(survey, net, p, axis * side, w)
                        .filter(|car| !beside_road(car.position(), roads, Some(axis))),
                );
            }
        }
    }
}

fn shoulder(survey: &Survey, net: &Classifier, p: Vec2, axis: Vec2, w: f32) -> Option<Vehicle> {
    let size = survey.image.width() as f32;
    let center = p / survey.meters + (size - 1.) * 0.5;
    let border = sampling::evaluate([0., 0.])[11] as f32;
    if center.min_element() < border || center.max_element() > size - border {
        return None;
    }
    let sample =
        |x: f32, y: f32| survey.sample(center + (axis.perp() * x + axis * y) / survey.meters);
    let [lane, inboard, middle, outboard, offset, ..] =
        curb::evaluate([w.into(), 0., 0., 0., 0., 0.]).map(|v| v as f32);
    let road =
        [-2, -1, 0, 1, 2].map(|j| sample(lane, sampling::evaluate([0., j.into()])[7] as f32));
    let paved = road.iter().filter(|&&c| pavement(c)).count() as f64;
    if curb::evaluate([w.into(), paved, 0., 0., 0., 0.])[8] == 0. {
        return None;
    }
    let background = road.into_iter().sum::<Vec3>() / 5.;
    let mut best = None;
    for across in [inboard, middle, outboard] {
        let pixel = |x: f32, y: f32| sample(across + x, y);
        let Some((score, length)) = classify(&pixel, background, paved, net) else {
            continue;
        };
        if best
            .as_ref()
            .is_some_and(|v: &Vehicle| v.confidence >= score)
        {
            continue;
        }
        let q = p + axis.perp() * offset;
        best = Some(Vehicle {
            x: q.x,
            z: q.y,
            yaw: axis.x.atan2(-axis.y),
            length,
            bus: false,
            curb: true,
            color: paint(&pixel),
            confidence: score,
        });
    }
    best
}

fn classify(
    sample: &impl Fn(f32, f32) -> Vec3,
    bg: Vec3,
    paved: f64,
    net: &Classifier,
) -> Option<(f32, f32)> {
    let change = |x, y| contrast::evaluate([(sample(x, y) - bg).abs().max_element().into()])[0];
    let center = change(0., 0.);
    if center == 0. {
        return None;
    }
    let mut body = 0.;
    let mut ends = 0.;
    for side in -1..=1 {
        let x = sampling::evaluate([side.into(), 0.])[8] as f32;
        for j in -2..=2 {
            body += change(x, sampling::evaluate([0., j.into()])[9] as f32);
        }
        for j in [-1, 1] {
            ends += change(x, sampling::evaluate([j.into(), 0.])[10] as f32);
        }
    }
    let evaluate = |score| curb::evaluate([0., paved, center, body, ends, score]);
    let [.., length, width, _, inspect] = evaluate(0.);
    if inspect == 0. {
        return None;
    }
    let patch = network::patch(
        |u, v| evidence(sample(u * width as f32, v * length as f32))[4],
        Some(evidence(bg)[4]),
    );
    let score = net.score(&patch);
    (evaluate(score.into())[5] > 0.).then_some((score, length as f32))
}
