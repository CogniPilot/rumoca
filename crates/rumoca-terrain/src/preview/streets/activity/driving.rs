//! Sample the shared kinematic traffic model on the surveyed lane geometry.
//! Store time stations separately from odometry. Hosts can seek without replay.
use super::{Route, Survey, distance, usable};
use crate::rules::{traffic_driver, traffic_lane, traffic_vehicle};
use glam::{Vec2, Vec3};
use std::collections::BTreeSet;

struct Sample {
    p: Vec3,
    station: f64,
    elapsed: f64,
    adjacent: Option<Vec3>,
}

fn lane(survey: &Survey<'_>, p: Vec2, axis: Vec2, bend: f32) -> (f64, Option<Vec3>) {
    let (mut width, mut alignment, mut conflict) = (0., 0., false);
    for span in survey.crossings.at(p).filter(|s| usable(s)) {
        let separation = distance(span.a.p, span.b.p, p);
        let dir = (span.b.p - span.a.p).normalize_or_zero();
        let parallel = axis.dot(dir).abs();
        conflict |= parallel < 0.8 && separation < span.road.width + 4.;
        if separation < 2.25 && parallel > alignment {
            width = span.road.width;
            alignment = parallel;
        }
    }
    let [clear, delay, lateral] = traffic_lane::evaluate([
        width.into(),
        alignment.into(),
        bend.into(),
        f64::from(conflict),
    ]);
    let next = if clear > 0. {
        survey.point(p - axis.perp() * lateral as f32, false)
    } else {
        None
    };
    (delay, next)
}

fn sample(survey: &Survey<'_>, r: &Route) -> Vec<Sample> {
    let n = r.points.len() - 1;
    let position = |i: usize| Vec2::from_slice(&r.points[i % n]);
    let mut elapsed = 0.;
    let mut previous = 0.;
    let mut result = Vec::new();
    for (i, point) in r.points.iter().enumerate() {
        let p = position(i);
        let before = p - position(i + n - 3);
        let after = position(i + 3) - p;
        let bend = before.normalize_or_zero().dot(after.normalize_or_zero());
        let (delay, adjacent) = lane(survey, p, (before + after).normalize_or_zero(), bend);
        let station = f64::from(point[3]);
        elapsed += (station - previous) * delay;
        result.push(Sample {
            p: Vec3::from_slice(point),
            station,
            elapsed,
            adjacent,
        });
        previous = station;
    }
    result
}

struct Plan {
    start: f64,
    run: f64,
    length: f64,
    duration: f64,
    pass: f64,
    gap: f64,
    pace: f64,
    laps: usize,
}

impl Plan {
    fn new(r: &Route, samples: &[Sample]) -> (Self, Option<u32>) {
        let last = samples.last().unwrap();
        let (start, run) = samples
            .split(|s| s.adjacent.is_none())
            .filter_map(|part| {
                Some((
                    part.first()?.station,
                    part.last()?.station - part.first()?.station,
                ))
            })
            .max_by(|a, b| a.1.total_cmp(&b.1))
            .unwrap_or_default();
        let draw = f64::from(r.id) / f64::from(u32::MAX);
        let [pass, partner, gap, laps, pace, id] =
            traffic_driver::evaluate([r.id.into(), r.speed.into(), draw, last.station, run]);
        let plan = Self {
            start,
            run,
            length: last.station,
            duration: last.elapsed,
            pass,
            gap,
            pace,
            laps: laps as usize,
        };
        (plan, (partner > 0.).then_some(id as u32))
    }

    fn project(&self, r: &Route, samples: &[Sample], id: u32) -> Route {
        let mut points = Vec::new();
        let mut wheel_travel = Vec::new();
        let mut origin = None;
        let mut previous = samples[0].p;
        let mut travel = 0.;
        for lap in 0..self.laps {
            for s in samples.iter().skip(usize::from(lap > 0)) {
                let [stamp, weight] = traffic_vehicle::evaluate([
                    s.station,
                    s.elapsed + self.duration * lap as f64,
                    lap as f64,
                    self.pass,
                    f64::from(id != r.id),
                    self.gap,
                    self.pace,
                    self.start,
                    self.run,
                    1.,
                    self.length,
                ]);
                let p = s.p.lerp(s.adjacent.unwrap_or(s.p), weight as f32);
                travel += previous.distance(p);
                previous = p;
                let clock = (stamp - *origin.get_or_insert(stamp)) as f32;
                points.push(p.extend(clock).to_array());
                wheel_travel.push(travel);
            }
        }
        Route {
            id,
            walk: false,
            speed: r.speed * self.pace as f32,
            offset: r.offset - origin.unwrap() as f32,
            activity: r.activity,
            threshold: r.threshold,
            points,
            wheel_travel,
        }
    }
}

pub(super) fn append(
    survey: &Survey<'_>,
    route: Route,
    ids: &mut BTreeSet<u32>,
    routes: &mut Vec<Route>,
) {
    let samples = sample(survey, &route);
    let (plan, other) = Plan::new(&route, &samples);
    routes.push(plan.project(&route, &samples, route.id));
    if let Some(id) = other
        && ids.insert(id)
    {
        routes.push(plan.project(&route, &samples, id));
    }
}
