//! Inferred sidewalk fixtures and the corresponding ground-light survey.
use super::{Crossings, Grid, Kind, Mesh, Region, Rgb, Span, dimensions};
use anyhow::Result;
use glam::{Vec2, Vec3};
use serde::Deserialize;
use std::{f32::consts::TAU, fs, path::Path};

#[derive(Deserialize)]
struct Footprint {
    outline: Vec<[f32; 2]>,
}

// Conservative clearance envelopes include the arm reaching toward the street.
#[derive(Default)]
struct Clearance {
    buildings: Vec<(Vec2, Vec2)>,
    crowns: Vec<(Vec2, f32)>,
    placed: Vec<Vec2>,
}

impl Clearance {
    fn new(footprints: Vec<Footprint>, trees: &[[f32; 5]]) -> Self {
        let mut result = Self::default();
        for f in footprints {
            let mut lo = Vec2::splat(f32::INFINITY);
            let mut hi = -lo;
            for point in f.outline {
                lo = lo.min(Vec2::from(point));
                hi = hi.max(Vec2::from(point));
            }
            result.buildings.push((lo - 1.4, hi + 1.4));
        }
        for &[x, y, _, radius, _] in trees {
            result
                .crowns
                .push((Vec2::new(x, y), (radius + 1.4).powi(2)));
        }
        result
    }

    fn reserve(&mut self, p: Vec2) -> bool {
        if self
            .buildings
            .iter()
            .any(|&(a, b)| p.cmpge(a).all() && p.cmple(b).all())
            || self
                .crowns
                .iter()
                .any(|&(q, r2)| q.distance_squared(p) <= r2)
            || self
                .placed
                .iter()
                .any(|q| q.distance_squared(p) < 14. * 14.)
        {
            return false;
        }
        self.placed.push(p);
        true
    }
}

pub(super) fn draw(
    mesh: &mut Mesh,
    spans: &[Span],
    crossings: &Crossings,
    grid: &Grid,
    region: &Region,
    objects: &Path,
    trees: &[[f32; 5]],
) -> Result<Vec<u8>> {
    let mut lights = Vec::new();
    let footprints = serde_json::from_slice(&fs::read(objects.join(&region.footprints))?)?;
    let mut clear = Clearance::new(footprints, trees);
    for span in spans {
        let Some((side, lamp)) = candidate(span) else {
            continue;
        };
        let line = |offset| {
            span.line(grid, (span.road.width + offset) * side)
                .map(Vec3::from)
        };
        let mut base = anchor(
            line(dimensions().curb_width),
            line(dimensions().walk_width),
            side,
        );
        base.z += grid.at(base.x, -base.y);
        let p = base.truncate();
        let inward = span.a.p.midpoint(span.b.p) - p;
        if inward.length() < span.road.width + dimensions().curb_width
            || crossings.approach(span).is_some()
            || crossings.near(p, |o| {
                span.intersects(o, p, base.z, 5.)
                    || (o.a.grade.is_some() && span.intersects(o, p, base.z + 4.8, 3.))
            })
            || !clear.reserve(p)
        {
            continue;
        }
        let inward = inward.normalize().extend(0.);
        if lamp {
            streetlamp(
                mesh,
                base,
                inward,
                span.road.kind,
                span.road.id,
                &mut lights,
            );
        } else {
            hydrant(mesh, base, inward);
        }
    }
    Ok(lights)
}

// Halfway along the slab, one fifth of its width in from the curb.
// The opposite sidewalk has the mirrored triangle diagonal.
fn anchor(inner: [Vec3; 2], outer: [Vec3; 2], side: f32) -> Vec3 {
    let i = usize::from(side > 0.);
    inner[0].midpoint(inner[1]) + (outer[i] - inner[i]) * 0.2 + Vec3::Z * dimensions().curb_height
}

// Alternate sides by distance along each path.
fn candidate(span: &Span) -> Option<(f32, bool)> {
    if span.a.grade.is_some() || span.b.grade.is_some() {
        return None;
    }
    let [side, lamp] = crate::rules::street_fixture::evaluate([
        span.road.kind as u8 as f64,
        span.road.id as f64,
        span.distance.into(),
        span.a.p.distance(span.b.p).into(),
    ]);
    (side != 0.).then_some((side as f32, lamp > 0.))
}

const IRON: Rgb = [0.064, 0.078, 0.085];
const ENAMEL: Rgb = [0.47, 0.045, 0.019];

fn streetlamp(
    mesh: &mut Mesh,
    p: Vec3,
    toward: Vec3,
    kind: Kind,
    road: usize,
    lights: &mut Vec<u8>,
) {
    let up = |h| p + Vec3::Z * h;
    let steel = [0.16, 0.18, 0.19];
    column(mesh, IRON, up(-0.12), up(0.42), [0.155, 0.10]);
    column(mesh, steel, up(0.4), up(5.35), [0.088, 0.053]);
    let [east, north, top, source, red, green, blue, power] =
        crate::rules::street_luminaire::evaluate(
            [
                p.x,
                p.y,
                p.z,
                toward.x,
                toward.y,
                kind as u8 as f32,
                road as f32,
            ]
            .map(f64::from),
        )
        .map(|x| x as f32);
    // The shared ground-light reader expects Y-up positions, sRGB8, signed
    // circuit (-1 for urban), an omni axis and a milli-unit power.
    lights.extend(
        [east, source, -north]
            .into_iter()
            .flat_map(f32::to_le_bytes),
    );
    lights.extend([red as u8, green as u8, blue as u8, 255, 0, 0]);
    lights.extend(((power * 1000.).round() as u16).to_le_bytes());
    let head = Vec3::new(east, north, top);
    column(mesh, steel, up(5.31), head, [0.05, 0.04]);
    column(mesh, IRON, head, head + Vec3::Z * 0.115, [0.27, 0.14]);
    column(
        mesh,
        [0.92, 0.87, 0.73],
        head - Vec3::Z * 0.05,
        head,
        [0.17, 0.245],
    );
}

fn hydrant(mesh: &mut Mesh, p: Vec3, toward: Vec3) {
    let up = |h| p + Vec3::Z * h;
    column(mesh, ENAMEL, up(-0.1), up(0.6), [0.13, 0.12]);
    column(mesh, IRON, up(0.58), up(0.62), [0.15; 2]);
    column(mesh, ENAMEL, up(0.62), up(0.74), [0.15, 0.045]);
    for side in [-1., 1.] {
        column(
            mesh,
            ENAMEL,
            up(0.48),
            up(0.48) + toward.cross(Vec3::Z) * side * 0.2,
            [0.072; 2],
        );
    }
    column(mesh, IRON, up(0.4), up(0.4) + toward * 0.19, [0.094, 0.08]);
}

fn column(mesh: &mut Mesh, color: Rgb, a: Vec3, b: Vec3, [r, s]: [f32; 2]) {
    let axis = (b - a).normalize();
    let u = axis.any_orthonormal_vector();
    let v = axis.cross(u);
    let rim = std::array::from_fn::<_, 6, _>(|i| {
        let (sin, cos) = (i as f32 * TAU / 6.).sin_cos();
        u * cos + v * sin
    });
    for (i, &p) in rim.iter().enumerate() {
        let q = rim[(i + 1) % rim.len()];
        let [x, y, z, w] = [a + p * r, a + q * r, b + q * s, b + p * s];
        for face in [[x, y, z], [x, z, w], [a, y, x], [b, w, z]] {
            mesh.tri(color, face.map(|p| p.to_array()));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn streetlight_survey_matches_the_head_in_y_up_metres() {
        let mut lights = vec![];
        streetlamp(
            &mut Mesh::default(),
            Vec3::new(3., 4., 200.),
            Vec3::Y,
            Kind::Residential,
            0,
            &mut lights,
        );
        let [x, y, z] = std::array::from_fn(|i| {
            f32::from_le_bytes(lights[4 * i..4 * i + 4].try_into().unwrap())
        });
        assert_eq!(x, 3.);
        assert!((y - 205.56).abs() < 1e-4 && (z + 5.02).abs() < 1e-4);
        assert_eq!(&lights[12..18], &[255, 217, 163, 255, 0, 0]);
        let mut add = |east, road| {
            streetlamp(
                &mut Mesh::default(),
                Vec3::new(east, 4., 200.),
                Vec3::Y,
                Kind::Residential,
                road,
                &mut lights,
            )
        };
        add(35., 0);
        add(35., 2);
        assert_eq!(&lights[12..15], &lights[32..35]);
        assert_ne!(&lights[18..20], &lights[38..40]);
        assert_ne!(&lights[32..35], &lights[52..55]);
    }

    #[test]
    fn anchor_follows_the_sidewalk_triangle_on_either_side() {
        let inner = [Vec3::ZERO, Vec3::X * 3.];
        let outer = [Vec3::Y * 2., Vec3::new(3., 2., 1.)];
        let p = Vec3::new(1.5, 0.4, dimensions().curb_height);
        assert_eq!(anchor(inner, outer, -1.), p);
        assert_eq!(anchor(inner, outer, 1.), p + Vec3::Z * 0.2);
    }

    #[test]
    fn rejects_buildings_tree_crowns_and_repeated_stations() {
        let block = Footprint {
            outline: vec![[5., 7.], [12., 7.], [12., 14.]],
        };
        let mut space = Clearance::new(vec![block], &[[20., 10., 215., 3., 9.]]);
        assert!(!space.reserve(Vec2::new(8., 8.)));
        assert!(!space.reserve(Vec2::new(13., 8.)));
        assert!(!space.reserve(Vec2::new(24., 10.)));
        assert!(space.reserve(Vec2::new(27., 10.)));
        assert!(!space.reserve(Vec2::new(32., 10.)));
    }
}
