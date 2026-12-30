//! Test the actual street footprint against stems. The survey and its
//! building/tree coverage statistics are unchanged by preview exclusions.
use super::{Cell, Mesh, cell};
use crate::preview::trees::stem_clearance;
use glam::Vec2;
use std::collections::BTreeMap;

type Face = [Vec2; 3];

// Test the interior and then each edge. A vertical curb face projects to a
// segment, which still needs clearing even though its projected area is zero.
fn intersects([a, b, c]: Face, p: Vec2, radius: f32) -> bool {
    let orientation = (b - a).perp_dot(c - a);
    let mut inside = orientation != 0.;
    for (u, v) in [(a, b), (b, c), (c, a)] {
        let d = v - u;
        let offset = p - u;
        inside &= orientation * d.perp_dot(offset) >= 0.;
        let t = (offset.dot(d) / d.length_squared().max(f32::EPSILON)).clamp(0., 1.);
        if (offset - d * t).length_squared() <= radius * radius {
            return true;
        }
    }
    inside
}

fn buckets(low: Vec2, high: Vec2) -> impl Iterator<Item = Cell> {
    let (x0, y0) = cell(low);
    let (x1, y1) = cell(high);
    (x0..=x1).flat_map(move |x| (y0..=y1).map(move |y| (x, y)))
}

pub(super) fn retain_off_street(mesh: &Mesh, records: &mut Vec<[f32; 5]>) {
    // Index stem envelopes, which are much sparser than the pavement faces.
    let mut cells: BTreeMap<Cell, Vec<usize>> = BTreeMap::new();
    let mut stems = Vec::with_capacity(records.len());
    for &[east, north, _, crown, _] in records.iter() {
        let p = Vec2::new(east, north);
        let radius = stem_clearance(crown) + 0.10;
        for slot in buckets(p - radius, p + radius) {
            cells.entry(slot).or_default().push(stems.len());
        }
        stems.push((p, radius, false));
    }
    for face @ [a, b, c] in mesh.footprints() {
        let slots = buckets(a.min(b).min(c), a.max(b).max(c));
        for &i in slots.filter_map(|slot| cells.get(&slot)).flatten() {
            let (p, r, blocked) = &mut stems[i];
            *blocked = *blocked || intersects(face, *p, *r);
        }
    }
    let mut included = stems.into_iter();
    records.retain(|_| !included.next().unwrap().2);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn projected_curb_and_reversed_footprints_clear_stem_radii() {
        let [a, b, c] = [Vec2::ZERO, Vec2::X, Vec2::Y];
        assert!(intersects([a, b, c], Vec2::splat(0.25), 0.01));
        assert!(intersects([a, c, b], Vec2::splat(0.25), 0.01));
        assert!(!intersects([a, c, b], Vec2::splat(0.8), 0.2));
        assert!(intersects([a, b, b], Vec2::new(0.3, -0.18), 0.2));
        assert!(!intersects([a, b, b], Vec2::new(2., 0.), 0.2));
    }

    #[test]
    fn exclude_stems_across_cell_edges_but_allow_crown_overhang() {
        let mut mesh = Mesh::default();
        let line = |north| [[12., north, 215.], [19.99, north, 215.]];
        mesh.asphalt.strip([0.1; 3], line(-6.), line(-2.));
        mesh.concrete.strip([0.3; 3], line(-2.), line(0.));
        let stem = |x, y| [x, y, 215., 2., 8.];
        let mut trees = vec![
            stem(15., -4.),
            stem(16., -1.),
            stem(20.05, -1.),
            stem(16., 1.5),
            stem(15., 4.),
        ];
        retain_off_street(&mesh, &mut trees);
        assert_eq!(trees, vec![stem(16., 1.5), stem(15., 4.)]);
    }
}
