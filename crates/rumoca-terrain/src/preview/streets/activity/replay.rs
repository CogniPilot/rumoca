//! Exercise the exported JSON with both consumers' station lookup strategies.
//! Use the host projections, including the reversible clock and LOD policy.
#[cfg(test)]
mod tests;

use crate::rules::{fleet_actor, street_pose, street_progress, walker_joint, walker_look};
use anyhow::Result;
use serde::Deserialize;
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::Path,
};

// Decode the actual JSON numbers as doubles like both Lab hosts.
#[derive(Deserialize)]
struct Tracks {
    routes: Vec<Track>,
}
#[derive(Deserialize)]
struct Track {
    id: u32,
    walk: bool,
    speed: f64,
    offset: f64,
    activity: [f64; 2],
    threshold: f64,
    points: Vec<[f64; 4]>,
    #[serde(default, rename = "wheelTravel")]
    wheel: Vec<f64>,
}

impl Track {
    fn locate(&self, station: f64, cursor: Option<&mut usize>) -> usize {
        let last = self.points.len() - 1;
        let Some(i) = cursor else {
            return self
                .points
                .partition_point(|p| p[3] <= station)
                .clamp(1, last);
        };
        if station < self.points[*i - 1][3] {
            *i = 1;
        }
        while *i < last && station >= self.points[*i][3] {
            *i += 1;
        }
        *i
    }

    fn projection(&self, i: usize, station: f64, travel: f64, eye: [f64; 3]) -> [f64; 14] {
        let last = self.points.len() - 1;
        let [a, b, c, d] = self.points[i - 1];
        let [e, f, g, h] = self.points[i];
        let [pe, pn, pu, ps] = self.points[if i == 1 { last - 1 } else { i - 2 }];
        let [ne, nn, nu, ns] = self.points[if i == last { 1 } else { i + 1 }];
        let t0 = self.wheel.get(i - 1).copied().unwrap_or(d);
        let t1 = self.wheel.get(i).copied().unwrap_or(h);
        let [x, y, z] = eye;
        let length = self.points[last][3];
        street_pose::evaluate([
            station,
            travel,
            self.speed,
            f64::from(self.walk),
            x,
            y,
            z,
            a,
            b,
            c,
            d,
            e,
            f,
            g,
            h,
            t0,
            t1,
            pe,
            pn,
            pu,
            ps,
            ne,
            nn,
            nu,
            ns,
            length,
            self.id.into(),
        ])
    }

    fn progress(&self, time: f64, sun: f64) -> Option<[f64; 3]> {
        let [night, day] = self.activity;
        let length = self.points.last()?[3];
        Some(street_progress::evaluate([
            time,
            self.speed,
            self.offset,
            length,
            sun,
            night,
            day,
            self.threshold,
        ]))
    }
}

// The comparison uses the site's own generated equations, including any
// discrepancies between the staged browser bundle and the terrain sources.
type Tick = (f64, f64, [f64; 3]);

#[derive(Deserialize)]
struct BrowserSample {
    id: u32,
    progress: [f64; 3],
    end: Option<usize>,
    pose: Option<[f64; 14]>,
    look: Option<[f64; 13]>,
    joints: Option<[[f64; 4]; 14]>,
    car: Option<[f64; 4]>,
}

#[derive(Default, Debug)]
struct Comparison {
    pedestrians: usize,
    vehicles: usize,
    inactive: usize,
    maxima: BTreeMap<&'static str, f64>,
}

impl Comparison {
    fn check(
        &mut self,
        (route, time): (u32, f64),
        field: &'static str,
        native: &[f64],
        web: &[f64],
    ) {
        assert_eq!(native.len(), web.len());
        let maximum = self.maxima.entry(field).or_default();
        for (i, (&a, &b)) in native.iter().zip(web).enumerate() {
            let error = (a - b).abs();
            assert!(
                error <= 1e-9,
                "Route {route} at {time}s, {field}[{i}] native {a} versus browser {b}"
            );
            assert_eq!(
                a as f32, b as f32,
                "Route {route} at {time}s, {field}[{i}] differs at render precision"
            );
            *maximum = maximum.max(error);
        }
    }

    fn compare(&mut self, track: &Track, (time, sun, eye): Tick, web: BrowserSample) {
        assert_eq!(track.id, web.id);
        let key = (track.id, time);
        let progress = track.progress(time, sun).unwrap();
        self.check(key, "progress", &progress, &web.progress);
        let [station, active, travel] = progress;
        if active == 0. {
            assert!(web.pose.is_none());
            self.inactive += 1;
            return;
        }
        let end = track.locate(station, None);
        assert_eq!(Some(end), web.end, "Route and time {key:?}");
        let pose = track.projection(end, station, travel, eye);
        let other = web.pose.unwrap();
        self.check(key, "position", &pose[..3], &other[..3]);
        self.check(key, "quaternion", &pose[3..7], &other[3..7]);
        self.check(key, "pose", &pose[7..], &other[7..]);
        let id = f64::from(track.id);
        if track.walk {
            self.pedestrians += 1;
            assert_eq!(walker_look::evaluate([id]), web.look.unwrap(), "Actor {id}");
            for (i, joint) in web.joints.unwrap().iter().enumerate() {
                let rig = walker_joint::evaluate([(i + 1) as f64, pose[7], pose[8]]);
                self.check(key, "joint", &rig, joint);
            }
        } else {
            self.vehicles += 1;
            let [ex, ey, ez] = eye;
            let car =
                fleet_actor::evaluate([id, ex, ey, ez, pose[0], pose[1], pose[2], pose[10], sun]);
            self.check(key, "car", &car, &web.car.unwrap());
        }
    }
}

fn compare_activity(site: &Path, path: &Path) -> Result<()> {
    let Tracks { routes } = if path.extension().is_some_and(|ext| ext == "gz") {
        serde_json::from_reader(flate2::read::GzDecoder::new(fs::File::open(path)?))?
    } else {
        serde_json::from_slice(&fs::read(path)?)?
    };
    let eye = [0., 190., 0.];
    // A 60 Hz tick, a pause, large seeks, the night draw and a rewind.
    let ticks: [Tick; 8] = [
        (0., 1., eye),
        (1. / 60., 1., eye),
        (15.25, 1., eye),
        (15.25, 1., eye),
        (421.7, -1., [450., 220., -340.]),
        (4000., 0., [-270., 172., 130.]),
        (0., 1., eye),
        (15.25, 1., eye),
    ];
    let output = std::process::Command::new("node")
        .arg(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/tests/activity-parity.mjs"
        ))
        .arg(site.join("sim/generated/scene-projections.mjs"))
        .arg(path)
        .arg(serde_json::to_string(&ticks)?)
        .output()?;
    anyhow::ensure!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let frames: Vec<Vec<BrowserSample>> = serde_json::from_slice(&output.stdout)?;
    assert_eq!(frames.len(), ticks.len());
    let mut report = Comparison::default();
    for (tick, frame) in ticks.into_iter().zip(frames) {
        assert_eq!(frame.len(), routes.len());
        for (route, row) in routes.iter().zip(frame) {
            report.compare(route, tick, row);
        }
    }
    assert!(report.pedestrians > 0 && report.vehicles > 0 && report.inactive > 0);
    println!("{} ({} routes) {report:?}", path.display(), routes.len());
    Ok(())
}

/// Compare every survey of a staged Lab site with its generated browser
/// projections, which run in Node.
pub(crate) fn check(site: &Path) -> Result<()> {
    let mut paths = BTreeSet::new();
    for entry in fs::read_dir(site.join("library/models"))? {
        let dir = entry?.path();
        let index = dir.join("tiles.json");
        if index.is_file() {
            let map: serde_json::Value = serde_json::from_slice(&fs::read(index)?)?;
            if let Some(name) = map["activity"].as_str() {
                paths.insert(dir.join(name));
                continue;
            }
        }
        let legacy = dir.join("activity.json");
        if legacy.is_file() {
            paths.insert(legacy);
        }
    }
    anyhow::ensure!(
        !paths.is_empty(),
        "No street activity files under {}",
        site.display()
    );
    for path in paths {
        compare_activity(site, &path)?;
    }
    Ok(())
}
