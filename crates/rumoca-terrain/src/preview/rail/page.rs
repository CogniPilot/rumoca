//! Input from pinned vector tiles, in the same ENU frame as the live streets.
use super::{Ground, Plan, Solid, Track, join_bridges, station};
use crate::geodata::Raster;
use anyhow::Result;
use glam::Vec2;
use serde::Deserialize;
use std::io::{self, Write};

#[derive(Deserialize)]
struct Path {
    points: Vec<[f32; 2]>,
    gauge: f64,
    width: f64,
    bridge: bool,
    platform: bool,
}

#[derive(Deserialize)]
struct Page {
    grid: Raster,
    tracks: Vec<Path>,
    stations: Vec<[f32; 2]>,
    #[serde(default)]
    boxes: Vec<Solid>,
}

// OpenMapTiles labels both bus and rail waiting areas as "platform".
// Only drape an edge by a train track, allowing for a double-sided platform.
fn beside_rail(p: Vec2, tracks: &[Track]) -> bool {
    tracks.iter().any(|t| {
        t.points.array_windows().any(|&[a, b]| {
            let u = (b - a).normalize_or_zero();
            let delta = p - a;
            let gap = delta - u * delta.dot(u).clamp(0., a.distance(b));
            gap.length_squared() < 12. * 12.
        })
    })
}

fn generate(page: Page) -> Result<Vec<u8>> {
    let Page {
        grid,
        tracks,
        stations,
        boxes,
    } = page;
    grid.check()?;
    let west = grid.west as f32;
    let north = -grid.south as f32;
    let span = (grid.step * (grid.side - 1) as f64) as f32;
    let ground = Ground {
        min: Vec2::new(west, north - span),
        max: Vec2::new(west + span, north),
        sample: &|p| grid.sample(p.x.into(), -f64::from(p.y)),
    };
    let (mut tracks, platforms): (Vec<_>, Vec<_>) = tracks
        .into_iter()
        .filter_map(|line| {
            Track::new(
                line.points.into_iter().map(Vec2::from).collect(),
                line.platform,
                line.bridge,
                line.gauge,
                line.width,
            )
        })
        .partition(|t| !t.platform);
    join_bridges(&mut tracks);
    let mut platforms = platforms;
    platforms.retain(|line| line.points.iter().any(|&p| beside_rail(p, &tracks)));
    tracks.extend(platforms);
    let stops: Vec<_> = stations.into_iter().map(Vec2::from).collect();
    let buildings = boxes
        .into_iter()
        .filter_map(|bounds| station::Building::mapped(bounds, &stops))
        .collect();
    let plan = Plan { tracks, buildings };
    plan.draw(&ground, &mut Vec::new()).glb()
}

pub(crate) fn write() -> Result<()> {
    let page = serde_json::from_reader(io::stdin().lock())?;
    io::stdout().write_all(&generate(page)?)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn one_owner_per_aligned_boundary_and_matching_grades() {
        let a = Vec2::new(10., 0.);
        let b = Vec2::new(10., 10.);
        let west = Ground {
            min: Vec2::ZERO,
            max: Vec2::splat(10.),
            sample: &|p| p.x,
        };
        let east = Ground {
            min: a,
            max: Vec2::new(20., 10.),
            sample: &|p| p.x,
        };
        assert!(west.clip(a, b).is_none());
        assert_eq!(east.clip(a, b), Some((a, b)));
        let line = (Vec2::new(5., 6.), Vec2::new(16., 6.));
        let p = west.clip(line.0, line.1).unwrap().1;
        let q = east.clip(line.0, line.1).unwrap().0;
        assert_eq!(p, q);
        assert_eq!(west.at(p), east.at(q));
    }

    #[test]
    fn station_decorates_only_the_matching_rotated_shell() {
        let shell = [5., 3., 17., 4., 18., 3.5, std::f32::consts::FRAC_PI_2];
        assert!(station::Building::mapped(shell, &[Vec2::new(17., 4.)]).is_some());
        assert!(station::Building::mapped(shell, &[Vec2::new(7., 15.)]).is_none());
    }

    #[test]
    fn bus_platform_does_not_count_as_a_station() {
        let track = Track::new(vec![Vec2::ZERO, Vec2::X * 64.], false, false, 1435., 0.).unwrap();
        let tracks = [track];
        assert!(beside_rail(Vec2::new(27., 3.), &tracks));
        assert!(!beside_rail(Vec2::new(26., 47.), &tracks));
    }
}
