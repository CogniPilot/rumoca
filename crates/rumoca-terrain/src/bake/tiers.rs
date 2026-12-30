//! Nested massing from measured DSM plateaus. This never supplies training labels.
use crate::{
    Grid, Site,
    geometry::{Building, Layer, WALL_DROP, ring},
    rules::{roof_level, roof_mask, roof_tiers},
};
use geo::{
    Area, BooleanOps, BoundingRect, Contains, Coord, MapCoords, MultiPolygon, Point, Polygon, Rect,
    algorithm::bool_ops::unary_union,
};
use glam::DVec2;
use std::collections::BTreeMap;

type Samples = Vec<(DVec2, f64)>;

// Surface is the height above *each* pixel's ground. Convert the DSM to
// absolute NAVD88 before subtracting the building's single reference plane.
pub(super) fn samples(
    site: &Site,
    grid: &Grid,
    poly: &Polygon,
    base: f64,
    valid: std::ops::Range<f64>,
) -> (usize, Samples) {
    let [w, s, e, n] = site.bounds;
    let dx = (e - w) * site.scale() / grid.width as f64;
    let dy = (n - s) * site.scale() / grid.height as f64;
    let (cx, cy) = (grid.width as f64 * 0.5, grid.height as f64 * 0.5);
    let Some(bb) = poly.bounding_rect() else {
        return (0, Vec::new());
    };
    let mut points = Vec::new();
    let mut total = 0;
    let x0 = (cx + bb.min().x / dx) as usize;
    let x1 = ((cx + bb.max().x / dx).ceil() as usize).min(grid.width);
    let y0 = (cy - bb.max().y / dy) as usize;
    let y1 = ((cy - bb.min().y / dy).ceil() as usize).min(grid.height);
    for row in y0..y1 {
        for col in x0..x1 {
            let x = (col as f64 + 0.5 - cx) * dx;
            let y = (cy - row as f64 - 0.5) * dy;
            if !poly.contains(&Point::new(x, y)) {
                continue;
            }
            total += 1;
            let i = row * grid.width + col;
            let z = f64::from(grid.surface[i] + grid.ground[i]) - base;
            if valid.contains(&z) {
                points.push((DVec2::new(x, y), z));
            }
        }
    }
    (total, points)
}

// Rank five-bin peaks, then recover the median of the narrow central band
// rather than snapping a continuous roof elevation to the histogram grid.
fn levels(samples: &Samples, width: f64, limit: usize) -> Vec<f64> {
    let mut bins = BTreeMap::new();
    for &(_, z) in samples {
        *bins.entry((z / width).round() as i32).or_insert(0usize) += 1;
    }
    let total = |i: i32, r: i32| bins.range(i - r..=i + r).map(|(_, v)| *v).sum::<usize>();
    let mut peaks: Vec<_> = bins
        .keys()
        .map(|&i| (total(i, 2), total(i, 1), i))
        .collect();
    peaks.sort_unstable_by(|a, b| b.cmp(a));
    let mut result = Vec::<f64>::new();
    for (count, core, i) in peaks {
        let separation = |z: f64| {
            result
                .iter()
                .map(|v| (z - *v).abs())
                .fold(f64::MAX, f64::min)
        };
        let keep = |z| {
            roof_level::evaluate([
                samples.len() as f64,
                count as f64,
                core as f64,
                separation(z),
            ])[0]
                > 0.
        };
        let z = i as f64 * width;
        if !keep(z) {
            continue;
        }
        let mut band: Vec<_> = samples
            .iter()
            .filter_map(|&(_, h)| ((h - z).abs() <= 1.5 * width).then_some(h))
            .collect();
        if band.is_empty() {
            continue;
        }
        let mid = band.len() / 2;
        let h = *band.select_nth_unstable_by(mid, f64::total_cmp).1;
        if keep(h) {
            result.push(h);
        }
        if result.len() >= limit {
            break;
        }
    }
    result.sort_unstable_by(f64::total_cmp);
    result
}

// Align the mask to the longest mapped wall. Accumulate the nine adjacent
// votes before polygonization so isolated trees do not become storeys.
fn classify(samples: &Samples, axis: DVec2, pitch: f64, low: f64, high: f64) -> MultiPolygon {
    let cutoff = roof_mask::evaluate([low, high, 0., 0.])[0];
    let mut votes = BTreeMap::<(i32, i32), [u32; 2]>::new();
    for &(p, z) in samples {
        let x = (axis.dot(p) / pitch).floor() as i32;
        let y = (axis.perp_dot(p) / pitch).floor() as i32;
        for i in 0..9 {
            let record = votes.entry((x + i % 3 - 1, y + i / 3 - 1)).or_default();
            record[0] += u32::from(z >= cutoff);
            record[1] += 1;
        }
    }
    let cells: Vec<_> = votes
        .into_iter()
        .filter_map(|((x, y), [above, count])| {
            let [_, occupied] = roof_mask::evaluate([low, high, above.into(), count.into()]);
            let (x, y) = (f64::from(x), f64::from(y));
            (occupied > 0.).then(|| Rect::new([x, y], [x + 1., y + 1.]).to_polygon())
        })
        .collect();
    unary_union(&cells).map_coords(|p| {
        let q = (axis * p.x + axis.perp() * p.y) * pitch;
        Coord { x: q.x, y: q.y }
    })
}

fn slab(b: &Building, p: &Polygon, low: f64, high: f64) -> Building {
    // All wall bottoms are extruded by WALL_DROP. Align a setback exactly
    // with the terrace underneath it without a strip of coplanar cladding.
    let base = b.base + low as f32 + WALL_DROP;
    Building {
        outline: ring(p.exterior()),
        holes: p.interiors().iter().map(ring).collect(),
        base,
        height: b.base + high as f32 - base,
        rise: 0.,
        street: None,
        layer: Layer::Setback,
        ..b.clone()
    }
}

/// The first slab keeps the original mapped outline and courtyards.
/// A missing or ambiguous second level leaves the fallback untouched.
pub(super) fn extract(site: &Site, grid: &Grid, b: &mut Building) -> Vec<Building> {
    let poly = b.polygon();
    let area = poly.unsigned_area();
    let [candidate, _, min, max, bin, pitch, patch, limit] = roof_tiers::evaluate([area, 0., 0.]);
    if candidate < 1. {
        return vec![];
    }
    let (total, data) = samples(site, grid, &poly, b.base.into(), min..max);
    if roof_tiers::evaluate([area, total as f64, data.len() as f64])[1] < 1. {
        return vec![];
    }
    let peaks = levels(&data, bin, limit as usize);
    if peaks.len() < 2 {
        return vec![];
    }
    let along = poly
        .exterior()
        .lines()
        .map(|l| DVec2::new(l.dx(), l.dy()))
        .max_by(|a, b| a.length_squared().total_cmp(&b.length_squared()))
        .unwrap()
        .normalize();
    let mut podium = b.clone();
    if podium.holes.is_empty() {
        crate::geometry::house_outline(&mut podium.outline);
    }
    let mut mask = MultiPolygon::new(vec![podium.polygon()]);
    let mut upper = Vec::new();
    let mut base = peaks[0];
    for &[low, high] in peaks.array_windows() {
        let mut clipped = mask.intersection(&classify(&data, along, pitch, low, high));
        clipped.0.retain(|p| p.unsigned_area() >= patch);
        if clipped.0.is_empty() {
            break;
        }
        if upper.is_empty() && area - clipped.unsigned_area() < patch {
            base = high;
            continue;
        }
        upper.extend(clipped.iter().map(|p| slab(b, p, low, high)));
        mask = clipped;
    }
    if !upper.is_empty() {
        b.rise = 0.;
        b.layer = Layer::Podium;
        b.height = base as f32;
    }
    upper
}

#[cfg(test)]
mod tests {
    use super::*;

    fn survey() -> (Site, Grid, Building) {
        let site = Site {
            name: "court",
            year: 2016,
            bounds: [-32., -32., 32., 32.],
        };
        let grid = Grid {
            width: 64,
            height: 64,
            ground: vec![200.; 4096],
            surface: vec![4.; 4096],
        };
        let b = Building {
            outline: vec![[-28., -24.], [28., -24.], [28., 24.], [-28., 24.]],
            holes: vec![vec![[12., -4.], [12., 4.], [20., 4.], [20., -4.]]],
            base: 200.,
            height: 18.8,
            rise: 2.,
            street: None,
            seed: 0,
            roof: [0.5; 3],
            layer: Layer::Whole,
            style: crate::geometry::Style::Masonry,
            colors: Default::default(),
        };
        (site, grid, b)
    }

    #[test]
    fn stepped_roof_uses_absolute_dsm_and_preserves_courtyard() {
        let (site, mut grid, mut b) = survey();
        for i in 0..grid.surface.len() {
            let x = i % 64;
            let slope = x as f32 / 16.;
            grid.ground[i] += slope;
            let roof = if x < 24 {
                4.
            } else if x < 40 {
                32.
            } else {
                64.
            };
            grid.surface[i] = roof - slope;
        }
        let upper = extract(&site, &grid, &mut b);
        assert_eq!(b.height, 4.);
        assert_eq!(upper.len(), 2);
        let mut prev = b;
        for (section, top) in upper.into_iter().zip([232., 264.]) {
            assert!((section.base - WALL_DROP - prev.base - prev.height).abs() < 0.001);
            assert_eq!(section.base + section.height, top);
            assert!(
                section
                    .polygon()
                    .difference(&prev.polygon())
                    .unsigned_area()
                    < 0.001
            );
            assert!(!section.polygon().contains(&Point::new(16., 0.)));
            assert!(section.polygon().contains(&Point::new(24., 0.)));
            assert!(!section.polygon().contains(&Point::new(-20., 0.)));
            prev = section;
        }
    }

    #[test]
    fn sparse_returns_and_isolated_equipment_leave_estimate_unchanged() {
        let (site, mut grid, mut b) = survey();
        for row in 20..25 {
            grid.surface[(row * 64 + 10)..(row * 64 + 15)].fill(65.);
        }
        assert!(extract(&site, &grid, &mut b).is_empty());
        grid.surface[..3000].fill(f32::NAN);
        grid.surface[3000..3400].fill(65.);
        assert!(extract(&site, &grid, &mut b).is_empty());
        assert_eq!((b.height, b.rise), (18.8, 2.));
    }
}
