//! Building shells in east, north, up metres. Detail never changes the roof profile.

pub(crate) mod courthouse;
mod front;
pub(crate) mod garage;
pub(crate) mod hangar;
mod open;
use crate::mesh::Mesh;
pub(crate) use front::Style;
use front::{Bays, Details, Palette};
use geo::{LineString, Polygon};
pub(crate) use open::House;

type Point = [f32; 3];
pub(crate) const WALL_DROP: f32 = 0.18;

// A one-ulp difference in the system hypot can swap a fitted facade or roof
// triangle. Use the same widened products and IEEE square root on both hosts.
pub(crate) fn planar_length(dx: f32, dy: f32) -> f32 {
    let (x, y) = (f64::from(dx), f64::from(dy));
    (x * x + y * y).sqrt() as f32
}

#[derive(Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum Layer {
    #[default]
    Whole,
    #[cfg(terrain_survey)]
    Podium,
    Setback,
    Courthouse,
    Hangar,
    Terminal,
}

#[derive(Clone)]
pub struct Building {
    /// Unclosed counterclockwise exterior in local east and north metres.
    pub outline: Vec<[f32; 2]>,
    /// Public street or aircraft access point in local east and north metres.
    pub street: Option<[f32; 2]>,
    /// Courtyard boundaries, either winding.
    pub holes: Vec<Vec<[f32; 2]>>,
    pub base: f32,
    pub layer: Layer,
    /// Height above base at the highest point, including rise.
    pub height: f32,
    pub rise: f32,
    pub colors: Palette,
    pub style: Style,
    pub roof: [f32; 3],
    pub seed: u64,
}

impl Building {
    pub(crate) fn polygon(&self) -> Polygon {
        let ring = |r: &Vec<[f32; 2]>| {
            LineString::from(r.iter().map(|p| p.map(f64::from)).collect::<Vec<_>>())
        };
        Polygon::new(ring(&self.outline), self.holes.iter().map(ring).collect())
    }
}

#[cfg(terrain_survey)]
pub(crate) fn ring(line: &LineString) -> Vec<[f32; 2]> {
    line.0
        .iter()
        .take(line.0.len().saturating_sub(1))
        .map(|p| [p.x as f32, p.y as f32])
        .collect()
}

pub fn building(mesh: &mut Mesh, b: &Building, near: bool) {
    if b.outline.len() < 3 || b.height <= 0. {
        return;
    }
    if b.layer == Layer::Courthouse {
        return courthouse::draw(mesh, b, near);
    }
    let streamed = mesh.interiors.proxy.is_some();
    let Palette { wall, trim, glass } = b.colors;
    let accent = wall.map(|v| v * 0.35);
    let paint = b.details(0., 0.).paint;
    let Some(profile) = Profile::new(b) else {
        return;
    };
    if b.layer == Layer::Hangar
        && let Some(proxy) = mesh.interiors.proxy
        && hangar::open(mesh, b, profile, proxy)
    {
        return;
    }
    let mut mount = Mount::default();
    let mut draw = |finish: Finish, points| {
        if !near
            && finish == Finish::Cladding
            && let Some(grid) = Bays::grid(b, points)
        {
            return mesh.facade(wall, points, grid);
        }
        let color = match finish {
            Finish::Cladding if b.layer == Layer::Hangar => return mesh.sheet(wall, points),
            Finish::Door if b.airside() => return mesh.sheet(wall.map(|c| c * 0.73), points),
            Finish::Cladding if b.style.masonry() => return mesh.wall(wall, points),
            Finish::Cladding => wall,
            Finish::Roof => {
                mount.observe(points);
                if b.airside() {
                    return mesh.sheet(b.roof, points);
                }
                return mesh.roof(b.roof, points);
            }
            Finish::Trim => trim,
            Finish::Inset => accent,
            Finish::Door => paint,
            Finish::Metal => [0.42, 0.33, 0.19],
            Finish::Glass if b.layer == Layer::Hangar => glass,
            Finish::Glass => return mesh.glass(glass, points),
            Finish::Pane(color) => return mesh.pane(color, points),
            Finish::Curtain(color) => color,
            Finish::Plaster => [0.73, 0.69, 0.61],
            Finish::Floor => [0.33, 0.20, 0.115],
        };
        mesh.tri(color, points);
    };
    if b.layer != Layer::Setback
        && !b.airside()
        && b.holes.is_empty()
        && let Some(corners) = b.outline.as_array::<4>()
        && let Some((front, span)) = rectangle(corners.map(|[x, y]| [x, y, b.base]))
    {
        if let Some(home) = house(&mut draw, b, front, span, near, streamed) {
            mesh.interiors.house(&home, b.base + b.height);
            mesh.houses.push(home);
        }
    } else {
        extrusion(&mut draw, b, profile, near);
    }
    if matches!(b.layer, Layer::Whole | Layer::Terminal) {
        mount.details(mesh, b, profile, near);
    }
}

fn rise(b: &Building, span: f32) -> f32 {
    crate::rules::facade_bays::evaluate([
        b.style as u8 as f64,
        b.height.into(),
        b.rise.into(),
        span.into(),
        b.outline.len() as f64,
        0.,
        0.,
    ])[0] as f32
}

/// Signed offset from the ridge along the short dimension of the footprint.
/// The same section cuts both the triangulation and each exterior or courtyard wall.
#[derive(Clone, Copy)]
struct Profile {
    along: [f32; 2],
    middle: f32,
    span: f32,
    top: f32,
    rise: f32,
}

impl Profile {
    fn new(b: &Building) -> Option<Self> {
        let outline = &b.outline;
        let edge = outline
            .iter()
            .enumerate()
            .filter_map(|(i, &[x, y])| {
                let [u, v] = outline[(i + 1) % outline.len()];
                Facade::new([x, y, 0.], [u, v, 0.])
            })
            .max_by(|a, b| a.width.total_cmp(&b.width))?;
        let extent = |[dx, dy]: [f32; 2]| {
            let mut min = f32::INFINITY;
            let mut max = f32::NEG_INFINITY;
            for &[x, y] in outline {
                let p = y * dx - x * dy;
                min = min.min(p);
                max = max.max(p);
            }
            (max - min, (max + min) * 0.5)
        };
        let [dx, dy] = edge.along;
        let (width, center) = extent(edge.along);
        let (length, other) = extent([-dy, dx]);
        let (along, span, middle) = if width <= length {
            (edge.along, width, center)
        } else {
            ([-dy, dx], length, other)
        };
        Some(Self {
            along,
            span,
            middle,
            top: b.base + b.height,
            rise: if b.airside() { b.rise } else { rise(b, span) },
        })
    }

    fn vertex(self, [x, y]: [f32; 2]) -> RoofPoint {
        let [dx, dy] = self.along;
        let side = y * dx - x * dy - self.middle;
        let side = if self.rise == 0. || side.abs() < 0.0001 {
            0.
        } else {
            side
        };
        let z = if side == 0. {
            self.top
        } else {
            self.top - self.rise * 2. * side.abs() / self.span
        };
        RoofPoint {
            point: [x, y, z],
            side,
        }
    }

    fn ridge(self, a: RoofPoint, b: RoofPoint) -> Option<Point> {
        if a.side * b.side >= 0. {
            return None;
        }
        // Always interpolate in the same direction for an exactly shared ridge vertex.
        let (p, q) = if a.side < 0. { (a, b) } else { (b, a) };
        let t = -p.side / (q.side - p.side);
        let at = |i: usize| p.point[i] + t * (q.point[i] - p.point[i]);
        Some([at(0), at(1), self.top])
    }

    fn triangle(self, draw: &mut Draw<'_>, nodes: [RoofPoint; 3]) {
        if !nodes.iter().any(|n| n.side > 0.) || !nodes.iter().any(|n| n.side < 0.) {
            draw(Finish::Roof, nodes.map(|n| n.point));
            return;
        }
        for sign in [-1., 1.] {
            self.slope(draw, nodes, sign);
        }
    }

    fn slope(self, draw: &mut Draw<'_>, nodes: [RoofPoint; 3], sign: f32) {
        let mut face = [[0.; 3]; 4];
        let mut count = 0;
        for (i, a) in nodes.into_iter().enumerate() {
            if sign * a.side >= 0. {
                face[count] = a.point;
                count += 1;
            }
            if let Some(peak) = self.ridge(a, nodes[(i + 1) % 3]) {
                face[count] = peak;
                count += 1;
            }
        }
        for i in 2..count {
            draw(Finish::Roof, [face[0], face[i - 1], face[i]]);
        }
    }
}

#[derive(Clone, Copy)]
struct RoofPoint {
    point: Point,
    side: f32,
}

fn wall_segment(draw: &mut Draw<'_>, base: f32, a: Point, b: Point) {
    let lower = |[x, y, _]: Point| [x, y, base - WALL_DROP];
    quad(draw, Finish::Cladding, [lower(a), lower(b), b, a]);
}

fn perimeter(
    draw: &mut Draw<'_>,
    ring: &[RoofPoint],
    profile: Profile,
    building: &Building,
    inner: bool,
    near: bool,
) {
    let [x, y, _] = ring[0].point;
    let area: f32 = ring
        .windows(2)
        .map(|p| {
            let [a, b, _] = p[0].point;
            let [u, v, _] = p[1].point;
            (a - x) * (v - y) - (b - y) * (u - x)
        })
        .sum();
    let flip = (area < 0.) != inner;
    let base = building.base;
    let edge = |i: usize| {
        let (p, q) = (ring[i], ring[(i + 1) % ring.len()]);
        if flip { (q, p) } else { (p, q) }
    };
    let side = |a: Point, b: Point| Facade::new([a[0], a[1], base], b);
    let entrance = if (near || building.airside()) && !inner && building.layer != Layer::Setback {
        frontage(
            building.street,
            (0..ring.len()).filter_map(|i| {
                let (p, q) = edge(i);
                Some((
                    i,
                    side(p.point, q.point)?,
                    p.point[2].min(q.point[2]) - base,
                ))
            }),
        )
    } else {
        None
    };
    for i in 0..ring.len() {
        let (p, q) = edge(i);
        let (a, b) = (p.point, q.point);
        if let Some(peak) = profile.ridge(p, q) {
            wall_segment(draw, base, a, peak);
            wall_segment(draw, base, peak, b);
        } else {
            wall_segment(draw, base, a, b);
        }
        if building.airside()
            && let Some(side) = side(a, b)
        {
            side.airfield(
                draw,
                building,
                profile.span,
                !inner && entrance == Some(i),
                near,
            );
        } else if near && let Some(side) = side(a, b) {
            side.openings(
                draw,
                a[2].min(b[2]) - base,
                building,
                entrance == Some(i),
                inner || ring.len() > 16,
            );
        }
    }
}

fn extrusion(draw: &mut Draw<'_>, b: &Building, profile: Profile, near: bool) {
    let mut coordinates = Vec::new();
    let mut vertices = Vec::new();
    let mut holes = Vec::new();
    for (part, ring) in std::iter::once(&b.outline).chain(&b.holes).enumerate() {
        if ring.len() < 3 {
            continue;
        }
        if part != 0 {
            holes.push(coordinates.len() / 2);
        }
        let start = vertices.len();
        coordinates.extend(ring.iter().flatten().map(|&x| f64::from(x)));
        vertices.extend(ring.iter().map(|&xy| profile.vertex(xy)));
        perimeter(draw, &vertices[start..], profile, b, part != 0, near);
    }
    let triangles = earcutr::earcut(&coordinates, &holes, 2).expect("two-dimensional footprint");
    for face in triangles.as_chunks::<3>().0 {
        profile.triangle(draw, face.map(|i| vertices[i]));
    }
}

/// Opposing walls of a mapped house need not be exactly parallel. Limit
/// rectification to high-coverage footprints, as in the Indianapolis prototypes.
fn rectangle(outline: [Point; 4]) -> Option<(Facade, f32)> {
    let [a, b, c, d] = outline;
    let area = ((c[0] - a[0]) * (d[1] - b[1]) - (c[1] - a[1]) * (d[0] - b[0])).abs() * 0.5;
    let mut best = None;
    let mut limit = area / 0.96;
    for (i, &p) in outline.iter().enumerate() {
        let edge = Facade::new(p, outline[(i + 1) % 4])?;
        let [dx, dy] = edge.along;
        let (mut left, mut right, mut bottom, mut top) = (0_f32, 0_f32, 0_f32, 0_f32);
        for q in outline {
            let (x, y) = (q[0] - p[0], q[1] - p[1]);
            let (u, v) = (x * dx + y * dy, y * dx - x * dy);
            left = left.min(u);
            right = right.max(u);
            bottom = bottom.min(v);
            top = top.max(v);
        }
        let (width, depth) = (right - left, top - bottom);
        if width.min(depth) < 1. || width * depth > limit {
            continue;
        }
        let corner = edge.point(right, -bottom, 0.);
        best = if width >= depth {
            Some((Facade::new(edge.point(left, -bottom, 0.), corner)?, depth))
        } else {
            Some((Facade::new(corner, edge.point(right, -top, 0.))?, width))
        };
        limit = width * depth;
    }
    best
}

fn house_corners(front: Facade, span: f32) -> [Point; 4] {
    [
        front.origin,
        front.point(front.width, 0., 0.),
        front.point(front.width, -span, 0.),
        front.point(0., -span, 0.),
    ]
}

/// Apply the same rectification to a four-corner house and its foundation.
#[cfg(terrain_survey)]
pub(crate) fn house_outline(outline: &mut [[f32; 2]]) {
    if let Some(corners) = outline.as_mut_array::<4>()
        && let Some((front, span)) = rectangle(corners.map(|[x, y]| [x, y, 0.]))
    {
        *corners = house_corners(front, span).map(|[x, y, _]| [x, y]);
    }
}

fn house(
    draw: &mut Draw<'_>,
    b: &Building,
    front: Facade,
    span: f32,
    near: bool,
    streamed: bool,
) -> Option<House> {
    let corners = house_corners(front, span);
    let rise = rise(b, span);
    let eaves = b.height - rise;
    // A height profile alone does not determine whether the ends are hipped.
    // Keep that choice stable across tiles and LODs.
    let hip = b.details(0., 0.).hip;
    let sides: [Facade; 4] =
        std::array::from_fn(|i| Facade::new(corners[i], corners[(i + 1) % 4]).unwrap());
    let entrance = frontage(
        b.street,
        sides
            .into_iter()
            .enumerate()
            .map(|(i, side)| (i, side, eaves)),
    );
    let mut home = entrance.and_then(|i| House::plan(b, &sides, i, eaves, near, streamed));
    for (i, side) in sides.into_iter().enumerate() {
        if let (Some(home), Some(entry)) = (&mut home, entrance) {
            home.wall(draw, side, (i + 4 - entry) % 4, b, eaves);
        } else {
            side.wall(draw, eaves, near, b, entrance == Some(i));
        }
        if rise > 0. && !hip && i % 2 == 1 {
            side.gable(draw, eaves, rise, near);
        }
    }
    if rise > 0. {
        roof(draw, pitched(front, span, eaves, rise, hip), hip, near);
    } else {
        quad(
            draw,
            Finish::Roof,
            corners.map(|[x, y, z]| [x, y, z + b.height]),
        );
    }
    if let Some(h) = &home {
        h.enclose(draw);
    }
    home
}

/// Place equipment inside the largest projected inscribed circle of any roof
/// triangle. It cannot bridge a courtyard, ridge or narrow attached extension.
#[derive(Default)]
struct Mount {
    center: Point,
    radius: f32,
    slope: [f32; 2],
}

impl Mount {
    fn observe(&mut self, [a, b, c]: Triangle) {
        let length = |p: Point, q: Point| planar_length(p[0] - q[0], p[1] - q[1]);
        let (l, m, n) = (length(b, c), length(c, a), length(a, b));
        let perimeter = l + m + n;
        let delta = |p: Point| [p[0] - a[0], p[1] - a[1], p[2] - a[2]];
        let ([x, y, z], [u, v, w]) = (delta(b), delta(c));
        let area = x * v - y * u;
        if area <= self.radius * perimeter {
            return;
        }
        self.radius = area / perimeter;
        self.center = std::array::from_fn(|i| (l * a[i] + m * b[i] + n * c[i]) / perimeter);
        self.slope = [(v * z - y * w) / area, (x * w - u * z) / area];
    }

    fn details(&self, mesh: &mut Mesh, b: &Building, profile: Profile, near: bool) {
        let [enabled, half, depth, height, r, g, blue, inset] =
            crate::rules::roof_mount::evaluate([
                b.height.into(),
                profile.span.into(),
                self.radius.into(),
                profile.rise.into(),
                f64::from(b.details(0., 0.).hip),
            ])
            .map(|v| v as f32);
        if enabled < 1. {
            return;
        }
        let [dx, dy] = profile.along;
        let [x, y, z] = self.center;
        let ring = |margin: f32, up: f32, sloped: bool| {
            let (l, w) = (half + margin, depth + margin);
            let [sx, sy] = if sloped { self.slope } else { [0., 0.] };
            [[-l, -w], [l, -w], [l, w], [-l, w]].map(|[s, t]| {
                let (u, v) = (dx * s - dy * t, dy * s + dx * t);
                let slope = u * sx + v * sy;
                [x + u, y + v, z + up + slope]
            })
        };
        let mut paint = |color, face| mesh.tri(color, face);
        let body = [r, g, blue];
        let metal = [0.19, 0.21, 0.23];
        let cap = [0.36, 0.36, 0.35];
        let mut block = |color: Point, base: [Point; 4], top: [Point; 4]| {
            for i in 0..4 {
                let j = (i + 1) % 4;
                quad(&mut paint, color, [base[i], base[j], top[j], top[i]]);
            }
            quad(&mut paint, color, top);
        };
        block(body, ring(0., -0.03, true), ring(0., height, false));
        if near {
            block(metal, ring(0.11, -0.02, true), ring(0.11, 0.055, true));
            block(
                cap,
                ring(0.06, height, false),
                ring(0.06, height + 0.09, false),
            );
            quad(
                &mut paint,
                [0.052, 0.054, 0.05],
                ring(inset, height + 0.10, false),
            );
        }
    }
}

// Prefer a wall whose outward normal faces the street. Penalize doors deep in a
// recess or facing a side lot. Without a usable street, choose the widest edge.
fn frontage(
    street: Option<[f32; 2]>,
    sides: impl Iterator<Item = (usize, Facade, f32)>,
) -> Option<usize> {
    sides
        .filter_map(|(i, side, h)| {
            let [e, n, _] = side.point(side.width * 0.5, 0., 0.);
            let [x, y] = street.unwrap_or([e, n]);
            let [dx, dy] = side.along;
            let outward = (x - e) * dy - (y - n) * dx;
            let along = (x - e) * dx + (y - n) * dy;
            let [eligible, score] = crate::rules::facade_front::evaluate(
                [side.width, h, outward, along].map(f64::from),
            );
            (eligible > 0.).then_some((i, score, side.width))
        })
        .min_by(|a, b| a.1.total_cmp(&b.1).then_with(|| b.2.total_cmp(&a.2)))
        .map(|row| row.0)
}

/// A counterclockwise wall edge, with positive offsets towards the street.
#[derive(Clone, Copy)]
struct Facade {
    origin: Point,
    along: [f32; 2],
    width: f32,
}

impl Facade {
    fn new(a: Point, b: Point) -> Option<Self> {
        let dx = b[0] - a[0];
        let dy = b[1] - a[1];
        let width = planar_length(dx, dy);
        if width <= 0.01 {
            return None;
        }
        Some(Self {
            origin: a,
            along: [dx / width, dy / width],
            width,
        })
    }

    fn point(&self, side: f32, offset: f32, height: f32) -> Point {
        let [x, y, z] = self.origin;
        let [dx, dy] = self.along;
        [
            x + side * dx + offset * dy,
            y + side * dy - offset * dx,
            z + height,
        ]
    }

    fn panel(&self, center: f32, half: f32, low: f32, high: f32, offset: f32) -> [Point; 4] {
        [
            self.point(center - half, offset, low),
            self.point(center + half, offset, low),
            self.point(center + half, offset, high),
            self.point(center - half, offset, high),
        ]
    }

    fn wall(&self, draw: &mut Draw<'_>, height: f32, near: bool, b: &Building, entrance: bool) {
        let half = self.width / 2.;
        quad(
            draw,
            Finish::Cladding,
            self.panel(half, half, -WALL_DROP, height, 0.),
        );
        if near {
            self.openings(draw, height, b, entrance, false);
        }
    }
}

/// The first four vertices lie on the extended eaves. The last two bound the ridge.
fn pitched(front: Facade, span: f32, eaves: f32, rise: f32, hip: bool) -> [Point; 6] {
    // A half-span inset gives the hips the same pitch as the long slopes.
    let half = 0.5 * span;
    let overhang = 0.25_f32.min(0.16 * half).min(0.4 * eaves * half / rise);
    let edge = eaves - rise * overhang / half;
    let inset = if hip { half } else { -overhang };
    let right = if hip && (front.width - span).abs() < 0.01 {
        inset
    } else {
        front.width - inset
    };
    [
        front.point(-overhang, overhang, edge),
        front.point(front.width + overhang, overhang, edge),
        front.point(front.width + overhang, -span - overhang, edge),
        front.point(-overhang, -span - overhang, edge),
        front.point(inset, -half, eaves + rise),
        front.point(right, -half, eaves + rise),
    ]
}

#[derive(Clone, Copy, PartialEq)]
enum Finish {
    Cladding,
    Roof,
    Trim,
    Door,
    Inset,
    Metal,
    Glass,
    Pane([f32; 4]),
    Curtain([f32; 3]),
    Plaster,
    Floor,
}

type Triangle = [Point; 3];
type Draw<'a> = dyn FnMut(Finish, Triangle) + 'a;

fn quad<T: Copy>(
    draw: &mut (impl FnMut(T, Triangle) + ?Sized),
    finish: T,
    [a, b, c, d]: [Point; 4],
) {
    draw(finish, [a, b, c]);
    draw(finish, [a, c, d]);
}

fn roof(draw: &mut Draw<'_>, points: [Point; 6], hip: bool, near: bool) {
    let square = hip && points[4] == points[5];
    let slopes: &[[usize; 3]] = if square {
        &[[0, 1, 4], [1, 2, 4], [2, 3, 4], [3, 0, 4]]
    } else if hip {
        &[
            [0, 1, 5],
            [0, 5, 4],
            [1, 2, 5],
            [2, 3, 4],
            [2, 4, 5],
            [3, 0, 4],
        ]
    } else {
        &[[0, 1, 5], [0, 5, 4], [2, 3, 4], [2, 4, 5]]
    };
    for face in slopes {
        draw(Finish::Roof, face.map(|i| points[i]));
    }
    if !near {
        return;
    }
    // Close the soffit and fascia so the overhang has visible thickness from below.
    let underside = points.map(|[x, y, z]| [x, y, z - 0.09]);
    for &[a, b, c] in slopes {
        draw(Finish::Trim, [underside[c], underside[b], underside[a]]);
    }
    let edge: &[usize] = if hip {
        &[0, 1, 2, 3, 0]
    } else {
        &[0, 1, 5, 2, 3, 4, 0]
    };
    for pair in edge.windows(2) {
        let (i, j) = (pair[0], pair[1]);
        quad(
            draw,
            Finish::Trim,
            [underside[i], underside[j], points[j], points[i]],
        );
    }
}

impl Facade {
    fn gable(&self, draw: &mut Draw<'_>, eaves: f32, rise: f32, near: bool) {
        let x = self.width * 0.5;
        draw(
            Finish::Cladding,
            [
                self.point(0., 0., eaves),
                self.point(self.width, 0., eaves),
                self.point(x, 0., eaves + rise),
            ],
        );
        if near && rise >= 1.2 && self.width >= 2.4 {
            let z = eaves + 0.42 * rise;
            quad(
                draw,
                Finish::Trim,
                self.panel(x, 0.39, z - 0.23, z + 0.23, 0.03),
            );
            for delta in [-0.16, -0.06, 0.04, 0.14] {
                quad(
                    draw,
                    Finish::Inset,
                    self.panel(x, 0.32, z + delta, z + delta + 0.055, 0.04),
                );
            }
        }
    }

    /// Give the sill or canopy a return on the underside and both ends.
    fn ledge(&self, draw: &mut Draw<'_>, x: f32, half: f32, z: f32, height: f32, depth: f32) {
        let front = self.panel(x, half, z, z + height, depth);
        let back = self.panel(x, half, z, z + height, 0.);
        quad(draw, Finish::Trim, front);
        for i in 0..4 {
            let j = (i + 1) % 4;
            quad(draw, Finish::Trim, [back[i], back[j], front[j], front[i]]);
        }
    }

    fn window(&self, draw: &mut Draw<'_>, x: f32, half: f32, floor: f32, pitch: f32, simple: bool) {
        let low = floor + 0.29 * pitch;
        let high = floor + 0.77 * pitch;
        let mid = 0.5 * (low + high);
        quad(draw, Finish::Glass, self.panel(x, half, low, high, 0.055));
        quad(
            draw,
            Finish::Trim,
            self.panel(x, half + 0.08, low - 0.09, high + 0.08, 0.035),
        );
        if !simple {
            quad(draw, Finish::Trim, self.panel(x, 0.026, low, high, 0.07));
            quad(
                draw,
                Finish::Trim,
                self.panel(x, half, mid - 0.025, mid + 0.025, 0.078),
            );
            self.ledge(draw, x, half + 0.12, low - 0.10, 0.075, 0.115);
        }
    }

    // A bevel from the masonry to the raised casing, then a shaded reveal
    // down to the recessed pane. The projecting sill closes the bottom edge.
    fn casing(&self, draw: &mut Draw<'_>, x: f32, half: f32, low: f32, high: f32) {
        self.reveal(draw, x, half, low, high, 0.025);
    }

    fn reveal(&self, draw: &mut Draw<'_>, x: f32, half: f32, low: f32, high: f32, back: f32) {
        let wall = self.panel(x, half + 0.11, low, high + 0.11, 0.);
        let rim = self.panel(x, half, low, high, 0.105);
        let inset = self.panel(x, half, low, high, back);
        for i in 1..4 {
            let j = (i + 1) % 4;
            quad(draw, Finish::Trim, [wall[i], wall[j], rim[j], rim[i]]);
            quad(draw, Finish::Inset, [rim[i], rim[j], inset[j], inset[i]]);
        }
        self.ledge(draw, x, half + 0.14, low - 0.095, 0.095, 0.16);
    }

    fn frontage_window(&self, draw: &mut Draw<'_>, x: f32, bay: f32, pitch: f32, shop: bool) {
        let (half, low, high, bar) = if shop {
            ((bay * 0.42).min(2.2), 0.38, (pitch - 0.25).min(2.8), 0.77)
        } else {
            ((bay * 0.24).min(0.90), 0.27 * pitch, 0.78 * pitch, 0.56)
        };
        self.casing(draw, x, half, low, high);
        quad(draw, Finish::Glass, self.panel(x, half, low, high, 0.025));
        quad(draw, Finish::Trim, self.panel(x, 0.032, low, high, 0.049));
        let mid = low + bar * (high - low);
        quad(
            draw,
            Finish::Trim,
            self.panel(x, half, mid - 0.027, mid + 0.027, 0.057),
        );
    }

    fn entrance(
        &self,
        draw: &mut Draw<'_>,
        x: f32,
        pitch: f32,
        shop: bool,
        details: &Details,
        depth: f32,
    ) {
        let half = if shop { 0.95 } else { 0.51 };
        let top = if shop { (pitch - 0.27).min(2.75) } else { 2.15 };
        self.casing(draw, x, half, 0.09, top);
        quad(draw, Finish::Door, self.panel(x, half, 0.09, top, 0.025));
        if shop {
            let head = top.min(2.18);
            for sign in [-1., 1.] {
                quad(
                    draw,
                    Finish::Glass,
                    self.panel(x + sign * 0.46, 0.407, 0.26, head - 0.08, 0.035),
                );
                quad(
                    draw,
                    Finish::Metal,
                    self.panel(x + sign * 0.055, 0.018, 0.81, 1.31, 0.083),
                );
            }
            if top > 2.35 {
                quad(
                    draw,
                    Finish::Glass,
                    self.panel(x, half - 0.075, head, top - 0.07, 0.035),
                );
            }
        } else {
            let low = details.glass_bottom;
            quad(draw, Finish::Glass, self.panel(x, 0.36, low, 2., 0.035));
            for sign in [-1., 1.] {
                let cx = x + sign * 0.208;
                quad(
                    draw,
                    Finish::Inset,
                    self.panel(cx, 0.165, 0.245, low - 0.1, 0.035),
                );
                quad(
                    draw,
                    Finish::Door,
                    self.panel(cx, 0.14, 0.27, low - 0.13, 0.047),
                );
            }
            quad(
                draw,
                Finish::Metal,
                self.panel(x + 0.40, 0.027, 0.90, 1.047, 0.057),
            );
            quad(
                draw,
                Finish::Metal,
                self.panel(x + 0.345, 0.072, 0.97, 1., 0.089),
            );
        }
        self.ledge(draw, x, half + 0.22, -WALL_DROP, 0.20, depth);
        if details.canopy != 0 {
            return;
        }
        let depth = if shop { 0.86 } else { 0.47 };
        self.ledge(draw, x, half + 0.24, top + 0.11, 0.085, depth);
    }

    fn openings(&self, draw: &mut Draw<'_>, height: f32, b: &Building, entry: bool, complex: bool) {
        if crate::rules::facade_front::evaluate([self.width.into(), height.into(), 0., 0.])[0] < 1.
        {
            return;
        }
        if b.style != Style::House {
            return self.commercial(draw, height, b, entry);
        }
        self.residential(draw, height, b, entry, complex, |_| false);
    }

    fn residential(
        &self,
        draw: &mut Draw<'_>,
        height: f32,
        b: &Building,
        entry: bool,
        complex: bool,
        occupied: impl Fn(f32) -> bool,
    ) {
        let front = entry.then_some(b);
        let Bays {
            floors,
            columns,
            door,
            depth,
            ..
        } = Bays::new(b.style, self.width, height);
        let pitch = height / floors as f32;
        let bay = self.width / columns as f32;
        let simple = complex || floors > 2 || columns > 6;
        for index in 0..floors * columns {
            let (floor, column) = (index / columns, index % columns);
            let x = bay * (column as f32 + 0.5);
            if floor == 0 && occupied(x) {
                continue;
            }
            match (front, floor) {
                (Some(b), 0) if column == columns / 2 => self.entrance(
                    draw,
                    door,
                    pitch,
                    false,
                    &b.details(self.width, pitch),
                    depth,
                ),
                (Some(_), 0) => self.frontage_window(draw, x, bay, pitch, false),
                _ => self.window(
                    draw,
                    x,
                    (bay * 0.22).min(0.82),
                    pitch * floor as f32,
                    pitch,
                    simple,
                ),
            }
        }
    }
}

/// Threshold, outward normal and space to the nearest corner on a
/// counterclockwise house whose eaves clear the entrance on every wall.
#[cfg(terrain_survey)]
pub(crate) fn front_step(
    outline: &[[f32; 2]],
    street: [f32; 2],
) -> Option<([f32; 2], [f32; 2], f32)> {
    let side = |i: usize| {
        let [a, b] = [i, (i + 1) % outline.len()].map(|k| {
            let [x, y] = outline[k];
            [x, y, 0.]
        });
        Facade::new(a, b)
    };
    let sides = (0..outline.len()).filter_map(|i| Some((i, side(i)?, f32::MAX)));
    let wall = side(frontage(Some(street), sides)?)?;
    let Bays { door: x, depth, .. } = Bays::new(Style::House, wall.width, 0.);
    let [a, b, _] = wall.point(x, depth, 0.);
    let [dx, dy] = wall.along;
    Some(([a, b], [dy, -dx], x.min(wall.width - x)))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sample(outline: Vec<[f32; 2]>, seed: u64) -> Building {
        Building {
            outline,
            holes: vec![],
            street: None,
            seed,
            base: 187.,
            layer: Layer::Whole,
            height: 7.,
            rise: 2.,
            roof: [0.2; 3],
            colors: Palette::default(),
            style: Style::House,
        }
    }

    #[test]
    fn congruent_roof_triangles_keep_the_same_equipment_mount() {
        // The alternate diagonal rounding previously selected the other half
        // of this rectangular roof on wasm32.
        let (a, b, c, d) = ([0., 0., 8.], [6.1, 0., 8.], [6.1, 5.4, 8.], [0., 5.4, 8.]);
        let mut mount = Mount::default();
        mount.observe([a, b, c]);
        let first = mount.center;
        assert!(first[0] > 3. && first[1] < 2.7);
        mount.observe([d, a, c]);
        assert_eq!(mount.center, first);
    }

    #[test]
    fn entry_faces_the_public_street_and_recesses_ground_glass() {
        let outline = [[0., 0.], [18., 0.], [18., 8.], [0., 8.]];
        let mut b = sample(outline.to_vec(), 5);
        let (front, span) = rectangle(outline.map(|[x, y]| [x, y, b.base])).unwrap();
        for (street, rise, expected) in [([24., 4.], 2., 1), ([9., 17.], 0., 2)] {
            b.street = Some(street);
            b.rise = rise;
            b.style = if expected == 2 {
                Style::Masonry
            } else {
                Style::House
            };
            let depth = |p: Point| if rise > 0. { p[0] - 18. } else { p[1] - 8. };
            let mut faces = Vec::new();
            house(
                &mut |kind, face| faces.push((kind, face)),
                &b,
                front,
                span,
                true,
                false,
            );
            let panels = |finish| {
                faces
                    .iter()
                    .filter_map(move |(kind, face)| (*kind == finish).then_some(*face))
            };
            assert_eq!(panels(Finish::Metal).count(), 4);
            assert!(
                panels(Finish::Metal)
                    .flatten()
                    .all(|p| depth(p) > 0. && p[2] < b.base + 1.4)
            );
            let panes = panels(Finish::Glass).filter(|face| {
                face.iter()
                    .all(|&p| (depth(p) - 0.035).abs() < 1e-4 && p[2] < b.base + 2.15)
            });
            assert_eq!(panes.count(), 2 * expected);
            assert!(faces.len() < 750);
        }
    }

    #[test]
    fn commercial_styles_share_a_flat_roof_but_change_bays_and_frames() {
        let outline = vec![[0., 0.], [24., 0.], [24., 15.], [0., 15.]];
        let mut b = sample(outline, 2);
        b.height = 15.;
        b.rise = 4.;
        let face = Facade::new([0., 0., b.base], [24., 0., b.base]).unwrap();
        let mut counts = Vec::new();
        for district in [20, 130, 210] {
            (b.style, b.colors) = Style::select(true, 360., [15., 11.], [district, 0], [100, 0], 0);
            assert_eq!(Profile::new(&b).unwrap().rise, 0.);
            let mut faces = Vec::new();
            face.openings(&mut |f, t| faces.push((f, t)), b.height, &b, true, false);
            assert!(faces.len() < 680);
            let panes = faces.iter().filter(|(f, _)| *f == Finish::Glass).count();
            counts.push((b.style, panes));
            let blade = faces.iter().any(|(_, t)| t.iter().all(|p| p[1] == -0.89));
            assert_eq!(blade, b.style != Style::Curtain);
        }
        assert_eq!(counts[0].0, Style::Masonry);
        assert_eq!(counts[1].0, Style::Ribbon);
        assert_eq!(counts[2].0, Style::Curtain);
        // Ribbon windows have individual panes at every mullion.
        assert!(counts[0].1 > 0 && counts[1].1 > counts[0].1, "{counts:?}");
    }

    #[test]
    fn a_high_rise_uses_the_same_two_triangles_per_distant_wall_as_a_house() {
        let outline = vec![[-25., 0.], [25., 0.], [25., 20.], [-25., 20.]];
        let mut b = sample(outline, 2);
        b.rise = 0.;
        for (style, height) in [(Style::House, 4.), (Style::Curtain, 86.)] {
            b.style = style;
            b.height = height;
            let mut mesh = Mesh::default();
            building(&mut mesh, &b, false);
            let bytes = mesh.district_glb(false).unwrap();
            let (doc, _) = crate::preview::glb::decode(&bytes).unwrap();
            let materials = doc["materials"].as_array().unwrap();
            let id = materials
                .iter()
                .position(|m| m["extras"]["facadeGrid"] == true)
                .unwrap();
            let parts = doc["meshes"][0]["primitives"].as_array().unwrap();
            let wall = parts.iter().find(|p| p["material"] == id).unwrap();
            for key in ["POSITION", "TEXCOORD_0"] {
                let slot = wall["attributes"][key].as_u64().unwrap() as usize;
                assert_eq!(doc["accessors"][slot]["count"], 4 * 6);
            }
            assert!(materials.iter().all(|m| m["name"] != "Glazing"));
        }
    }

    #[test]
    fn gabled_hipped_square_and_flat_roofs_retain_their_profiles() {
        for (seed, width, rise, count) in [
            (1, 14., 2., 4),
            (0, 14., 2., 6),
            (0, 8., 2., 4),
            (0, 14., 0., 2),
        ] {
            let outline = [[0., 0.], [width, 0.], [width, 8.], [0., 8.]];
            let mut b = sample(outline.to_vec(), seed);
            b.rise = rise;
            let (front, span) = rectangle(outline.map(|[x, y]| [x, y, b.base])).unwrap();
            let render = |near| {
                let mut faces = Vec::new();
                house(
                    &mut |finish, face| faces.push((finish, face)),
                    &b,
                    front,
                    span,
                    near,
                    false,
                );
                assert_eq!(
                    near,
                    faces.iter().any(|(finish, _)| *finish == Finish::Glass)
                );
                faces
                    .into_iter()
                    .filter_map(|(finish, face)| (finish == Finish::Roof).then_some(face))
                    .collect::<Vec<_>>()
            };
            let roof = render(true);
            assert_eq!(roof, render(false));
            assert_eq!(roof.len(), count);
            let top = roof.iter().flatten().map(|p| p[2]).reduce(f32::max);
            assert_eq!(top, Some(b.base + b.height));
        }
    }

    #[test]
    fn concave_footprint_preserves_courtyard_and_faces_up() {
        let mut b = sample(
            vec![[0., 0.], [8., 0.], [8., 8.], [4., 8.], [4., 3.], [0., 3.]],
            3,
        );
        b.holes.push(vec![[5., 1.], [7., 1.], [7., 4.], [5., 4.]]);
        let mut area = 0.;
        extrusion(
            &mut |kind, [a, b, c]| {
                if kind == Finish::Roof {
                    let cross = (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0]);
                    assert!(cross > 0.);
                    area += cross / 2.;
                }
            },
            &b,
            Profile::new(&b).unwrap(),
            true,
        );
        assert_eq!(area, 38.);
        let render = |near| {
            let mut mesh = Mesh::default();
            building(&mut mesh, &b, near);
            mesh.glb()
        };
        assert!(render(true).len() > render(false).len());
        assert_eq!(render(true), render(true));
    }

    fn shell_faces(b: &Building, profile: Profile, near: bool) -> Vec<[Point; 3]> {
        let mut faces = Vec::new();
        extrusion(
            &mut |kind, face| {
                if matches!(kind, Finish::Roof | Finish::Cladding) {
                    faces.push(face);
                }
            },
            b,
            profile,
            near,
        );
        faces
    }

    fn assert_watertight(shell: &[[Point; 3]], base: f32) {
        let mut edges = std::collections::BTreeMap::new();
        for (p, q) in shell.iter().flat_map(|&[a, b, c]| [(a, b), (b, c), (c, a)]) {
            if p[2] < base && q[2] < base {
                continue;
            }
            let [a, c] = [p, q].map(|v| v.map(f32::to_bits));
            *edges.entry((a.min(c), a.max(c))).or_insert(0) += if a < c { 1 } else { -1 };
        }
        assert!(edges.values().all(|&v| v == 0));
    }

    #[test]
    fn irregular_roof_and_walls_share_edges_across_ridge_and_courtyard() {
        let mut b = sample(
            vec![[0., 0.], [11., 0.], [11., 6.], [8., 6.], [8., 9.], [0., 9.]],
            1,
        );
        b.holes.push(vec![[2., 2.], [6., 2.], [6., 6.], [2., 6.]]);
        let profile = Profile::new(&b).unwrap();
        let shell = shell_faces(&b, profile, false);
        assert_eq!(shell, shell_faces(&b, profile, true));
        assert_watertight(&shell, b.base);
        let ridge = shell
            .iter()
            .flatten()
            .filter(|p| p[2] == profile.top)
            .count();
        assert!(ridge >= 4);
        assert!(
            shell
                .iter()
                .flatten()
                .any(|p| p[2] == profile.top - profile.rise)
        );
    }

    #[test]
    fn low_relief_and_shallow_large_spans_stay_flat() {
        let mut b = sample(vec![[0., 0.], [20., 0.], [20., 8.], [0., 8.]], 0);
        b.rise = 0.62;
        assert_eq!(rise(&b, 8.), 0.);
        b.rise = 1.8;
        assert_eq!(rise(&b, 8.), 1.8);
        assert_eq!(rise(&b, 34.), 0.);
    }

    fn slope(a: Point, b: Point, c: Point) -> f32 {
        let dx = b[0] - a[0];
        let dy = b[1] - a[1];
        let run = ((c[1] - a[1]) * dx - (c[0] - a[0]) * dy) / dx.hypot(dy);
        (c[2] - a[2]) / run
    }

    #[test]
    fn rotated_hip_slopes_meet_at_the_requested_height() {
        let front = Facade::new([3., 4., 185.], [15., 13., 185.]).unwrap();
        let roof = pitched(front, 8., 5., 2., true);
        for [a, b, c] in [
            [0, 1, 4],
            [0, 1, 5],
            [1, 2, 5],
            [2, 3, 5],
            [2, 3, 4],
            [3, 0, 4],
        ] {
            assert!((slope(roof[a], roof[b], roof[c]) - 0.5).abs() < 1e-5);
            assert_eq!(roof[c][2], 192.);
        }
    }

    #[test]
    fn gable_roof_and_window_project_out_from_the_facade() {
        let front = Facade::new([0., 0., 0.], [0., 10., 0.]).unwrap();
        let roof = pitched(front, 6., 3., 1.5, false);
        assert_eq!(roof[4], [-3., -0.25, 4.5]);
        assert_eq!(roof[5], [-3., 10.25, 4.5]);
        let pane = front.panel(5., 0.6, 1., 2., 0.05);
        assert!(pane.iter().all(|p| p[0] > 0.));
        assert!(Facade::new(pane[0], pane[0]).is_none());
    }
}
