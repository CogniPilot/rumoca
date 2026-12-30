//! The same wall intervals produce the visible shell and its oriented contacts.
//! The projected roof is unchanged when a hangar enters pedestrian range.
use super::super::{Building, Facade, Mesh, Point, Profile, frontage};
use crate::rules::{hangar_section, hangar_structure};

fn box_at(wall: Facade, x: f32, y: f32, z: f32, size: [f32; 3]) -> [f32; 7] {
    let [e, n, h] = wall.point(x, -y, z);
    [
        e,
        n,
        h,
        size[0] / 2.,
        size[1] / 2.,
        size[2] / 2.,
        wall.along[1].atan2(wall.along[0]),
    ]
}

fn sheet(mesh: &mut Mesh, color: [f32; 3], [a, b, c, d]: [Point; 4]) {
    for tri in [[a, b, c], [a, c, d], [c, b, a], [d, c, a]] {
        mesh.sheet(color, tri);
    }
}

struct Skin<'a> {
    mesh: &'a mut Mesh,
    facade: Facade,
    gauge: f32,
    tint: [f32; 3],
}

impl Skin<'_> {
    fn wall(&mut self, x: f32, width: f32, bottom: f32, top: f32) {
        if width <= 0. || top <= bottom {
            return;
        }
        let panel = self.facade.panel(x, width / 2., bottom, top, 0.);
        sheet(self.mesh, self.tint, panel);
    }

    fn contact(&mut self, x: f32, width: f32, bottom: f32, top: f32) {
        if width > 0. && top > bottom {
            self.mesh.interiors.boxes.push(box_at(
                self.facade,
                x,
                self.gauge / 2.,
                (top + bottom) / 2.,
                [width, self.gauge, top - bottom],
            ));
        }
    }

    fn bay(&mut self, center: f32, width: f32, pitch: f32, top: f32) {
        let post = (pitch - width) / 2.;
        for sign in [-1., 1.] {
            let x = center + sign * (pitch - post) / 2.;
            self.wall(x, post, -0.35, top);
        }
    }

    fn pane(&mut self, x: f32, width: f32, sill: f32, lintel: f32) {
        if width <= 0. {
            return;
        }
        let [a, b, c, d] = self.facade.panel(x, width / 2., sill, lintel, 0.);
        for tri in [[a, b, c], [a, c, d]] {
            self.mesh.pane([0.42, 0.58, 0.67, 0.23], tri);
        }
    }
}

fn wall(mesh: &mut Mesh, b: &Building, side: Facade, span: f32, front: bool) {
    let height = b.height - b.rise;
    let [count, opening, clear, head, sill, lintel, pane, gauge, lift] =
        hangar_section::evaluate([side.width, height, span, f32::from(front)].map(f64::from))
            .map(|v| v as f32);
    let pitch = side.width / count;
    let mut skin = Skin {
        mesh,
        facade: side,
        gauge,
        tint: b.colors.wall,
    };
    if opening > 0. {
        let center = (opening - 0.5) * pitch;
        let left = center - clear / 2.;
        let right = center + clear / 2.;
        skin.contact(left / 2., left, -0.35, height);
        skin.contact((right + side.width) / 2., side.width - right, -0.35, height);
    } else {
        skin.contact(side.width / 2., side.width, -0.35, height);
    }
    for i in 1..=count as usize {
        let center = (i as f32 - 0.5) * pitch;
        let open = opening as usize == i;
        let width = if open { clear } else { pane };
        skin.bay(center, width, pitch, height);
        if open {
            skin.wall(center, width, -0.35, lift);
            skin.wall(center, width, head, height);
            skin.contact(center, width, head, height);
            sheet(
                skin.mesh,
                b.colors.trim,
                side.panel(center, width / 2., head, head + gauge, 0.06),
            );
        } else {
            skin.wall(center, width, -0.35, sill);
            skin.wall(center, width, lintel, height);
            skin.pane(center, width, sill, lintel);
        }
        let x = center - pitch / 2.;
        sheet(
            skin.mesh,
            b.colors.trim,
            side.panel(x + gauge / 2., gauge / 2., 0., height, 0.04),
        );
    }
}

// Slice in the direction of the entrance. Each interval covers only the
// mapped outline, including separate wings of a concave footprint.
struct Plan {
    front: Facade,
    polygon: Vec<[f32; 2]>,
    min: f32,
    max: f32,
}

impl Plan {
    fn from(b: &Building, front: Facade) -> Self {
        let [u, v] = front.along;
        let [e, n, _] = front.origin;
        let polygon: Vec<_> = b
            .outline
            .iter()
            .map(|&[x, y]| [(x - e) * u + (y - n) * v, (y - n) * u - (x - e) * v])
            .collect();
        let (min, max) = polygon
            .iter()
            .fold((0f32, 0f32), |(lo, hi), p| (lo.min(p[1]), hi.max(p[1])));
        Self {
            front,
            polygon,
            min,
            max,
        }
    }

    fn spans(&self, y: f32, mut apply: impl FnMut(f32, f32)) {
        let mut hits = Vec::new();
        let mut a = *self.polygon.last().unwrap();
        for &b in &self.polygon {
            if (a[1] > y) != (b[1] > y) {
                hits.push(a[0] + (b[0] - a[0]) * (y - a[1]) / (b[1] - a[1]));
            }
            a = b;
        }
        hits.sort_by(f32::total_cmp);
        for &[lo, hi] in hits.as_chunks::<2>().0 {
            if hi > lo {
                apply((hi + lo) / 2., hi - lo);
            }
        }
    }

    fn structure(&self, mesh: &mut Mesh, b: &Building, lift: f32) {
        let depth = self.max - self.min;
        let height = b.height - b.rise;
        let side = self.front;
        let [count, spacing, drop, gauge, slab, radius, power] =
            hangar_structure::evaluate([depth, side.width, height].map(f64::from))
                .map(|v| v as f32);
        let straight = self.polygon.len() == 4
            && self
                .polygon
                .iter()
                .all(|p| p[1].abs().min((p[1] - depth).abs()) < 0.02);
        let sections = if straight { 1 } else { depth.ceil() as usize };
        let step = depth / sections as f32;
        for i in 0..sections {
            let y = self.min + (i as f32 + 0.5) * step;
            self.spans(y, |x, w| {
                let size = [w, step, slab];
                mesh.interiors
                    .boxes
                    .push(box_at(side, x, y, lift - slab / 2., size));
                let base = height - drop;
                mesh.interiors.boxes.push(box_at(
                    side,
                    x,
                    y,
                    (base + b.height) / 2.,
                    [w, step, b.height - base],
                ));
                let [e, n, h] = side.point(x - w / 2., step / 2. - y, lift);
                let [u, v] = side.along;
                mesh.interiors
                    .shelters
                    .push([e, n, h, u, v, w, step, height - lift]);
            });
        }
        for i in 0..count as usize {
            let y = self.min + (i as f32 + 0.5) * spacing;
            self.spans(y, |x, w| {
                if w < 2. {
                    return;
                }
                let at = |a, b, c| side.point(x + a, -y + b, height + c);
                let beam = |a: f32, b: f32| at(a * w * 0.5, 0., b * drop);
                sheet(
                    mesh,
                    b.colors.trim,
                    [beam(-1., -1.), beam(1., -1.), beam(1., 0.), beam(-1., 0.)],
                );
                let [e, n, h] = at(0., 0., -drop);
                mesh.interiors
                    .lights
                    .push([e, n, h - 0.04, radius, power, 1., 0.92, 0.80]);
                let lamp = |a: f32, b: f32| at(a * 0.7, b * gauge, -drop);
                let [a, b, c, d] = [lamp(-1., -1.), lamp(1., -1.), lamp(1., 1.), lamp(-1., 1.)];
                for tri in [[a, b, c], [a, c, d]] {
                    mesh.interiors
                        .lamps
                        .vertices_rgba([[1., 0.92, 0.8, 1.]; 3], tri, false);
                }
            });
        }
    }
}

pub(in crate::geometry) fn open(
    mesh: &mut Mesh,
    b: &Building,
    profile: Profile,
    proxy: usize,
) -> bool {
    let n = b.outline.len();
    let height = b.height - b.rise;
    if !b.holes.is_empty() || n > 256 || height < 2.6 {
        return false;
    }
    let vertices: Vec<_> = b.outline.iter().map(|&xy| profile.vertex(xy)).collect();
    let side = |i: usize| {
        let [x, y] = b.outline[i];
        Facade::new([x, y, b.base], vertices[(i + 1) % n].point)
    };
    let Some(entry) = frontage(b.street, (0..n).filter_map(|i| Some((i, side(i)?, height)))) else {
        return false;
    };
    let front = side(entry).unwrap();
    let [_, opening, _, _, _, _, _, _, lift] =
        hangar_section::evaluate([front.width, height, profile.span, 1.].map(f64::from))
            .map(|v| v as f32);
    if opening == 0. {
        return false;
    }
    let plan = Plan::from(b, front);
    if !(1.0..=512.).contains(&(plan.max - plan.min)) {
        return false;
    }
    let coords = b.outline.iter().flatten().copied().collect::<Vec<_>>();
    let Ok(indices) = earcutr::earcut(&coords, &[], 2) else {
        return false;
    };
    if indices.is_empty() {
        return false;
    }
    for i in 0..n {
        if let Some(f) = side(i) {
            wall(mesh, b, f, profile.span, i == entry);
        }
        let a = vertices[i];
        let c = vertices[(i + 1) % n];
        let mut gable = |p: Point, q: Point| {
            let low = |[x, y, _]: Point| [x, y, b.base + height];
            sheet(mesh, b.colors.wall, [low(p), low(q), q, p]);
        };
        if let Some(peak) = profile.ridge(a, c) {
            gable(a.point, peak);
            gable(peak, c.point);
        } else {
            gable(a.point, c.point);
        }
    }
    for face in indices.as_chunks::<3>().0 {
        let points = face.map(|i| vertices[i]);
        profile.triangle(
            &mut |_, [a, c, d]| {
                mesh.sheet(b.roof, [a, c, d]);
                mesh.sheet([0.46, 0.47, 0.48], [d, c, a]);
            },
            points,
        );
        mesh.interiors.deck.vertices_rgba(
            [[0.65, 0.65, 0.62, 1.]; 3],
            points.map(|p| [p.point[0], p.point[1], b.base + lift]),
            true,
        );
    }
    plan.structure(mesh, b, lift);
    mesh.interiors.replaced.push(proxy);
    true
}
