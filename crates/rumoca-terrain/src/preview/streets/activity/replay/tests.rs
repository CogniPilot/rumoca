use super::super::super::{Roadway, subdivide};
use super::super::{Crossings, Grid, Kind, export};
use super::*;
use crate::preview::surface::STEP;
use glam::Vec2;

fn bake(reverse: bool) -> Result<Vec<u8>> {
    let grid = Grid {
        size: 512.,
        z: (0..STEP * STEP)
            .map(|i| 184. + (i % STEP) as f32 * 0.015)
            .collect(),
    };
    let mut spans = Vec::new();
    for index in 0..6 {
        let id = if reverse { 5 - index } else { index };
        let road = Roadway {
            id,
            kind: Kind::Main,
            width: 7.,
            level: 0,
            oneway: false,
            lanes: 4,
            bridge: false,
        };
        let point = |s| {
            let p = Vec2::new(s, (id % 3) as f32 * 108. - 108.);
            if id < 3 { p } else { Vec2::new(p.y, p.x) }
        };
        let line = [(point(-108.), 0.), (point(108.), 1.)];
        subdivide(road, &line, None, &grid, 256., &mut spans);
    }
    let dir = tempfile::tempdir()?;
    let footprints = dir.path().join("footprints.json");
    let file = dir.path().join("activity.json");
    fs::write(&footprints, b"[]")?;
    export(&spans, &Crossings::new(&spans), &grid, &footprints, &file)?;
    Ok(fs::read(file)?)
}

#[derive(Debug, PartialEq)]
enum Rig {
    Person {
        look: [f64; 13],
        scale: [f64; 3],
        gait: [f64; 2],
        leg: [f64; 4],
    },
    Car {
        style: f64,
        travel: f64,
        roll: f64,
        lights: f64,
    },
}

#[derive(Debug, PartialEq)]
struct Actor {
    position: [f64; 3],
    rotation: [f64; 4],
    rig: Rig,
}
#[derive(Debug, PartialEq)]
struct Sample {
    actor: Actor,
    visible: bool,
    level: u8,
}

impl Track {
    fn sample(
        &self,
        time: f64,
        sun: f64,
        eye: [f64; 3],
        cursor: Option<&mut usize>,
    ) -> Option<Sample> {
        let [station, active, travel] = self.progress(time, sun)?;
        if active <= 0. {
            return None;
        }
        let i = self.locate(station, cursor);
        let pose = self.projection(i, station, travel, eye);
        let [
            x,
            y,
            z,
            qx,
            qy,
            qz,
            qw,
            phase,
            walking,
            visible,
            odometer,
            width,
            height,
            depth,
        ] = pose;
        let id = f64::from(self.id);
        let [ex, ey, ez] = eye;
        let (rig, level) = if self.walk {
            let look = walker_look::evaluate([id]);
            let leg = walker_joint::evaluate([6., phase, walking]);
            (
                Rig::Person {
                    look,
                    scale: [width, height, depth],
                    gait: [phase, walking],
                    leg,
                },
                0,
            )
        } else {
            let [style, level, roll, lights] =
                fleet_actor::evaluate([id, ex, ey, ez, x, y, z, odometer, sun]);
            (
                Rig::Car {
                    style,
                    travel: odometer,
                    roll,
                    lights,
                },
                level as u8,
            )
        };
        let actor = Actor {
            position: [x, y, z],
            rotation: [qx, qy, qz, qw],
            rig,
        };
        Some(Sample {
            actor,
            visible: visible > 0.,
            level,
        })
    }
}

type Frame = BTreeMap<u32, Sample>;
fn seek(tracks: &[Track], time: f64, sun: f64, cursors: &mut BTreeMap<u32, usize>) -> Frame {
    tracks
        .iter()
        .rev()
        .filter_map(|t| {
            let i = cursors.entry(t.id).or_insert(1);
            Some((t.id, t.sample(time, sun, [0., 190., 0.], Some(i))?))
        })
        .collect()
}

#[test]
fn actor_replay_survives_reordered_queries_seeks_and_lod_changes() -> Result<()> {
    let bytes = bake(false)?;
    assert!(
        bytes == bake(true)?,
        "Street discovery order changed the route file"
    );
    let Tracks { routes } = serde_json::from_slice(&bytes)?;
    let ids: BTreeSet<_> = routes.iter().map(|t| t.id).collect();
    assert_eq!(ids.len(), routes.len());
    for t in &routes {
        assert_eq!(t.points[0][..3], t.points.last().unwrap()[..3]);
        assert!(t.points.array_windows().all(|[a, b]| a[3] < b[3]));
        assert_eq!(t.wheel.len(), if t.walk { 0 } else { t.points.len() });
    }
    let reference = |time, sun| {
        routes
            .iter()
            .filter_map(|t| Some((t.id, t.sample(time, sun, [0., 190., 0.], None)?)))
            .collect::<Frame>()
    };
    let day = reference(15.25, 1.);
    assert!(day.len() > reference(15.25, -1.).len());
    let mut cursors = BTreeMap::new();
    for (time, sun) in [
        (0., 1.),
        (15.25, 1.),
        (421.7, -1.),
        (4000., 0.),
        (0., 1.),
        (15.25, 1.),
    ] {
        assert_eq!(seek(&routes, time, sun, &mut cursors), reference(time, sun));
    }
    let mut tested = BTreeSet::new();
    for t in &routes {
        let Some(base) = day.get(&t.id) else { continue };
        tested.insert(t.walk);
        let ahead = t.sample(15.5, 1., [0., 190., 0.], None).unwrap();
        assert_ne!(ahead.actor.position, base.actor.position);
        assert_ne!(ahead.actor.rig, base.actor.rig);
        let [x, y, z] = base.actor.position;
        for (distance, level) in [(0., 0), (80., 1), (200., 2), (800., 2), (0., 0)] {
            let eye = [x + distance, y, z];
            let sample = t.sample(15.25, 1., eye, cursors.get_mut(&t.id)).unwrap();
            assert_eq!(sample.actor, base.actor);
            assert_eq!(sample.visible, distance < 800.);
            if !t.walk {
                assert_eq!(sample.level, level);
            }
        }
    }
    assert_eq!(tested, BTreeSet::from([false, true]));
    Ok(())
}
