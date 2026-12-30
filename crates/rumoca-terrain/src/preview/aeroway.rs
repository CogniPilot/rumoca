//! Survey-relative aeroway surfaces. Merge paved footprints before draping
//! to give runway crossings, taxi turns and apron seams one ground owner.
mod overpass;

use super::{bay, region::Heights, streets};
use crate::{
    materials::Finish,
    rules::{
        aeroway_hold, aeroway_profile, runway_designator, runway_marking, runway_stripe,
        runway_touchdown,
    },
    sites::{TAPAWINGO, mercator},
};
use anyhow::{Result, ensure};
use geo::{
    BooleanOps, BoundingRect, Buffer, Distance, Euclidean, LineString, MinimumRotatedRect,
    MultiPolygon, Orient, Point, Polygon, algorithm::bool_ops::unary_union, orient::Direction,
};
use glam::{DVec2, Vec3};
use serde::Deserialize;
use serde_json::Value;
use std::{fs, path::Path};

pub use overpass::{departures, dynamic};

type Line = Vec<[f64; 2]>;
type Rings = Vec<Line>;

#[derive(Deserialize)]
struct Collection {
    features: Vec<Feature>,
}

#[derive(Deserialize)]
struct Feature {
    properties: Value,
    geometry: Geometry,
}

#[derive(Deserialize)]
#[serde(tag = "type", content = "coordinates")]
enum Geometry {
    Point([f64; 2]),
    LineString(Line),
    MultiLineString(Vec<Line>),
    Polygon(Rings),
    MultiPolygon(Vec<Rings>),
}

fn project(p: [f64; 2], chart: Option<bay::Chart>) -> Result<DVec2> {
    ensure!(
        p[0].abs() <= 180. && p[1].abs() < 90.,
        "Invalid aeroway position"
    );
    if let Some(chart) = chart {
        return Ok(chart
            .local(&bay::Point {
                lon: p[0],
                lat: p[1],
            })
            .into());
    }
    let [x, y] = mercator(p);
    Ok(DVec2::from(TAPAWINGO.local(x, y).map(f64::from)))
}

fn metres(tag: &Value) -> f64 {
    let w = tag.as_str().unwrap_or_default().trim();
    let m = match w.strip_suffix("ft") {
        Some(ft) => ft.trim().parse::<f64>().unwrap_or_default() * 0.3048,
        None => tag
            .as_f64()
            .or_else(|| w.trim_end_matches('m').trim().parse().ok())
            .unwrap_or_default(),
    };
    if m.is_finite() { m } else { 0. }
}

#[derive(Clone, Copy, Debug, PartialEq)]
struct End {
    number: u8,
    suffix: Option<u8>,
}

impl End {
    fn mapped(tags: &Value) -> [Option<Self>; 2] {
        let mut refs = tags["ref"].as_str().unwrap_or_default().split('/');
        let ends = std::array::from_fn(|_| refs.next().and_then(Self::read));
        if ends.iter().any(Option::is_some) {
            return ends;
        }
        // A free-form name is a designator only if it gives a reciprocal pair.
        let Some((a, b)) = tags["name"].as_str().and_then(|s| s.split_once('/')) else {
            return ends;
        };
        match (Self::read(a), Self::read(b)) {
            (Some(a), Some(b)) if a.number.abs_diff(b.number) == 18 => [Some(a), Some(b)],
            _ => ends,
        }
    }

    fn read(s: &str) -> Option<Self> {
        let code = s.trim();
        let suffix = match code.as_bytes().last()?.to_ascii_uppercase() {
            b'L' => Some(10),
            b'C' => Some(11),
            b'R' => Some(12),
            _ => None,
        };
        let number = code[..code.len() - usize::from(suffix.is_some())]
            .parse()
            .ok()?;
        (1..=36)
            .contains(&number)
            .then_some(Self { number, suffix })
    }

    fn glyphs(self) -> impl Iterator<Item = (f64, u8)> {
        [(-1., self.number / 10), (1., self.number % 10)]
            .into_iter()
            .chain(self.suffix.map(|s| (0., s)))
    }
}

#[derive(Clone, Copy)]
struct Axis {
    origin: DVec2,
    along: DVec2,
    span: f64,
    width: f64,
}

impl Axis {
    fn new(a: DVec2, b: DVec2, width: f64) -> Option<Self> {
        Some(Self {
            origin: a,
            along: (b - a).try_normalize()?,
            span: a.distance(b),
            width,
        })
    }

    fn closest(self, p: DVec2) -> DVec2 {
        self.origin + self.along * (p - self.origin).dot(self.along).clamp(0., self.span)
    }

    fn reversed(self) -> Self {
        Self {
            origin: self.origin + self.along * self.span,
            along: -self.along,
            ..self
        }
    }

    fn rectangle(self, station: f64, offset: f64, length: f64, breadth: f64) -> Polygon {
        let right = -self.along.perp();
        let center = self.origin + station * self.along + offset * right;
        let a = self.along * (0.5 * length);
        let b = right * (0.5 * breadth);
        let points = [
            center - a - b,
            center - a + b,
            center + a + b,
            center + a - b,
        ]
        .map(|p| p.to_array());
        Polygon::new(points.to_vec().into(), vec![])
    }

    fn approaches(&mut self, tags: &Value) -> [Option<End>; 2] {
        let mut ends = End::mapped(tags);
        let bearing = self.along.x.atan2(self.along.y).to_degrees();
        let first = ends[0].map_or(0, |end| end.number);
        let [width, reverse, ..] =
            aeroway_profile::evaluate([1., self.width, self.span, bearing, first.into()]);
        self.width = width;
        if first > 0 && reverse > 0. {
            ends.swap(0, 1);
        }
        ends
    }

    fn paint(self, end: Option<End>, detailed: f64, strokes: &mut Vec<Polygon>) {
        for model in [runway_stripe::evaluate, runway_touchdown::evaluate] {
            let stripe = |i| model([self.span, self.width, detailed, i]);
            for index in 0..stripe(0.)[0] as usize {
                let [_, u, v, l, w] = stripe(index as f64);
                strokes.push(self.rectangle(u, v, l, w));
            }
        }
        let Some(end) = end else { return };
        for (column, symbol) in end.glyphs() {
            for index in 0..7 {
                let [u, v, l, w, active] = runway_designator::evaluate([
                    self.span,
                    self.width,
                    detailed,
                    column,
                    symbol.into(),
                    index.into(),
                ]);
                if active > 0. {
                    strokes.push(self.rectangle(u, v, l, w));
                }
            }
        }
    }
}

fn union(polys: &[Polygon]) -> MultiPolygon {
    if polys.is_empty() {
        return MultiPolygon(Vec::new());
    }
    let oriented = polys
        .iter()
        .map(|p| p.orient(Direction::Default))
        .collect::<Vec<_>>();
    unary_union(&oriented)
}

struct Runway {
    axis: Axis,
    usable: Axis,
    ends: [Option<End>; 2],
    field: Polygon,
    priority: f64,
    detailed: f64,
}

impl Runway {
    // Equal-sized strips can share a midpoint. Resolve ties spatially, so
    // reordering OSM features cannot swap which set of stripes continues.
    fn order(&self, other: &Self) -> std::cmp::Ordering {
        let a = self.axis;
        let b = other.axis;
        let center = |ax: Axis| ax.origin + ax.along * (0.5 * ax.span);
        other
            .priority
            .total_cmp(&self.priority)
            .then_with(|| a.span.total_cmp(&b.span))
            .then_with(|| center(a).x.total_cmp(&center(b).x))
            .then_with(|| center(a).y.total_cmp(&center(b).y))
            .then_with(|| a.along.x.abs().total_cmp(&b.along.x.abs()))
            .then_with(|| (a.along.x * a.along.y).total_cmp(&(b.along.x * b.along.y)))
            .then_with(|| {
                other
                    .ends
                    .iter()
                    .flatten()
                    .count()
                    .cmp(&self.ends.iter().flatten().count())
            })
    }

    fn paint(&self) -> MultiPolygon {
        let mut strokes = Vec::new();
        self.usable.paint(self.ends[0], self.detailed, &mut strokes);
        self.usable
            .reversed()
            .paint(self.ends[1], self.detailed, &mut strokes);
        union(&strokes).intersection(&self.field)
    }
}

#[derive(Default)]
struct Plan {
    chart: Option<bay::Chart>,
    asphalt: Vec<Polygon>,
    concrete: Vec<Polygon>,
    runways: Vec<Runway>,
    extensions: Vec<(Axis, Polygon)>,
    yellow: Vec<Polygon>,
    taxi: Vec<Axis>,
    stops: Vec<DVec2>,
}

impl Plan {
    fn runway(&mut self, mut axis: Axis, tags: &Value, footprint: Option<Polygon>, concrete: bool) {
        let ends = axis.approaches(tags);
        let field =
            footprint.unwrap_or_else(|| axis.rectangle(0.5 * axis.span, 0., axis.span, axis.width));
        self.pave(field.clone(), concrete);
        if tags["runway"] == "displaced_threshold" {
            self.extensions.push((axis, field));
            return;
        }
        let [detailed, priority, inset] =
            runway_marking::evaluate([axis.span, axis.width, metres(&tags["length"])]);
        let usable = Axis {
            origin: axis.origin + inset * axis.along,
            span: axis.span - 2. * inset,
            ..axis
        };
        self.runways.push(Runway {
            axis,
            usable,
            ends,
            field,
            priority,
            detailed,
        });
    }

    fn extension_paint(&self, mut axis: Axis) -> MultiPolygon {
        let nearest = |p: DVec2| {
            self.runways
                .iter()
                .flat_map(|r| [r.axis.origin, r.axis.reversed().origin])
                .map(|q| q.distance_squared(p))
                .fold(f64::INFINITY, f64::min)
        };
        if nearest(axis.origin) < nearest(axis.reversed().origin) {
            axis = axis.reversed();
        }
        let stripe = |i| crate::rules::runway_extension::evaluate([axis.span, axis.width, i]);
        let mut strokes = Vec::new();
        for i in 0..stripe(0.)[0] as usize {
            let [_, u, v, l, w, angle] = stripe(i as f64);
            let stroke = Axis {
                origin: axis.origin + u * axis.along - v * axis.along.perp(),
                along: DVec2::from_angle(angle).rotate(axis.along),
                ..axis
            };
            strokes.push(stroke.rectangle(0., 0., l, w));
        }
        union(&strokes)
    }

    fn runway_layers(&mut self) -> (MultiPolygon, MultiPolygon) {
        self.runways.sort_by(Runway::order);
        let mut occupied = MultiPolygon(Vec::new());
        let mut white = Vec::new();
        for runway in &self.runways {
            let paint = runway.paint();
            white.extend(paint.difference(&occupied));
            occupied = occupied.union(&runway.field);
        }
        for (axis, field) in &self.extensions {
            let paint = self.extension_paint(*axis).intersection(field);
            white.extend(paint.difference(&occupied));
            occupied = occupied.union(field);
        }
        (occupied, union(&white))
    }

    fn pave(&mut self, p: Polygon, concrete: bool) {
        if concrete {
            self.concrete.push(p)
        } else {
            self.asphalt.push(p)
        }
    }

    fn line(&mut self, points: Line, tags: &Value, concrete: bool) -> Result<()> {
        let points = points
            .into_iter()
            .map(|p| project(p, self.chart))
            .collect::<Result<Vec<_>>>()?;
        let Some((&start, &last)) = points.first().zip(points.last()) else {
            return Ok(());
        };
        let width = metres(&tags["width"]);
        if tags["aeroway"] == "runway" {
            if let Some(axis) = Axis::new(start, last, width) {
                self.runway(axis, tags, None, concrete);
            }
        } else if tags["aeroway"] == "taxiway" && points.len() > 1 {
            let [w, _, stripe, ..] = aeroway_profile::evaluate([0., width, 0., 0., 0.]);
            self.taxi.extend(
                points
                    .array_windows()
                    .filter_map(|&[a, b]| Axis::new(a, b, w)),
            );
            let line = LineString::from(points.iter().map(|p| p.to_array()).collect::<Vec<_>>());
            for poly in line.buffer(0.5 * w) {
                self.pave(poly, concrete)
            }
            self.yellow.extend(line.buffer(0.5 * stripe));
        }
        Ok(())
    }

    fn area(&mut self, rings: Rings, tags: &Value, concrete: bool) -> Result<()> {
        let ring = |r: Line| -> Result<LineString> {
            let coords = r
                .into_iter()
                .map(|p| project(p, self.chart).map(|q| q.to_array()))
                .collect::<Result<Vec<_>>>()?;
            ensure!(coords.len() >= 3, "Short aeroway ring");
            Ok(coords.into())
        };
        let mut rings = rings.into_iter().map(ring);
        let Some(outer) = rings.next() else {
            return Ok(());
        };
        let poly = Polygon::new(outer?, rings.collect::<Result<Vec<_>>>()?);
        if tags["aeroway"] != "runway" {
            self.pave(poly, concrete);
            return Ok(());
        }
        // A mapped polygon already supplies the exact surface, including holes.
        // Use its long axis only for locating threshold and centre markings.
        let Some(rect) = poly.minimum_rotated_rect() else {
            return Ok(());
        };
        let [a, b, c, d, ..] = rect.exterior().0.as_slice() else {
            return Ok(());
        };
        let [mut a, mut b, mut c, mut d] = [a, b, c, d].map(|q| DVec2::new(q.x, q.y));
        if a.distance(b) < a.distance(d) {
            (a, b, c, d) = (b, c, d, a);
        }
        if let Some(axis) = Axis::new((a + d) / 2., (b + c) / 2., a.distance(d)) {
            self.runway(axis, tags, Some(poly), concrete);
        }
        Ok(())
    }

    fn add(
        &mut self,
        Feature {
            properties: tags,
            geometry,
        }: Feature,
    ) -> Result<()> {
        let role = tags["aeroway"].as_str().unwrap_or_default();
        if !matches!(role, "runway" | "taxiway" | "apron" | "holding_position") {
            return Ok(());
        }
        let surface = tags["surface"].as_str().unwrap_or_default();
        if matches!(
            surface,
            "grass" | "dirt" | "unpaved" | "gravel" | "sand" | "water"
        ) {
            return Ok(());
        }
        let slab = surface.starts_with("concrete") || (surface.is_empty() && role == "apron");
        match geometry {
            Geometry::Point(p) if role == "holding_position" => {
                self.stops.push(project(p, self.chart)?)
            }
            Geometry::Point(_) => (),
            Geometry::LineString(line) => self.line(line, &tags, slab)?,
            Geometry::MultiLineString(lines) => {
                for line in lines {
                    self.line(line, &tags, slab)?;
                }
            }
            Geometry::Polygon(rings) => self.area(rings, &tags, slab)?,
            Geometry::MultiPolygon(polys) => {
                for rings in polys {
                    self.area(rings, &tags, slab)?;
                }
            }
        }
        Ok(())
    }

    fn hold_points(&mut self) {
        for &stop in &self.stops {
            let distance = |ax: &Axis| ax.closest(stop).distance_squared(stop);
            let nearest = |a: &Axis, b: &Axis| distance(a).total_cmp(&distance(b));
            let Some(mut axis) = self.taxi.iter().copied().min_by(nearest) else {
                continue;
            };
            if distance(&axis) > (axis.width / 2.).powi(2) {
                continue;
            }
            axis.origin = axis.closest(stop);
            if let Some(runway) = self
                .runways
                .iter()
                .map(|r| &r.axis)
                .min_by(|a, b| nearest(a, b))
                && (runway.closest(stop) - stop).dot(axis.along) < 0.
            {
                axis.along = -axis.along;
            }
            let stripe = |i| aeroway_hold::evaluate([axis.width, i]);
            for index in 0..stripe(0.)[0] as usize {
                let [_, u, v, l, w] = stripe(index as f64);
                self.yellow.push(axis.rectangle(u, v, l, w));
            }
        }
    }

    fn clear_trees(&self, stems: &mut Vec<[f32; 5]>) {
        // Preserve the source polygons for broad-phase rejection. A union of
        // intersecting taxiways could have a box as large as the whole airport.
        let [.., verge] = aeroway_profile::evaluate([0.; 5]);
        let pavement = self
            .asphalt
            .iter()
            .chain(&self.concrete)
            .map(|poly| (poly, verge));
        let runways = self.runways.iter().map(|runway| {
            let axis = runway.axis;
            let [.., gap] = aeroway_profile::evaluate([1., axis.width, axis.span, 0., 0.]);
            (&runway.field, gap)
        });
        let mask: Vec<_> = runways
            .chain(pavement)
            .filter_map(|(poly, gap)| Some((poly.bounding_rect()?, poly, gap)))
            .collect();
        stems.retain(|&[east, north, _, radius, _]| {
            let (x, y) = (f64::from(east), f64::from(north));
            let point = Point::new(x, y);
            !mask.iter().any(|(bounds, poly, gap)| {
                let reach = *gap + f64::from(radius);
                x + reach >= bounds.min().x
                    && x - reach <= bounds.max().x
                    && y + reach >= bounds.min().y
                    && y - reach <= bounds.max().y
                    && Euclidean.distance(&point, *poly) <= reach
            })
        });
    }

    fn draw(mut self, step: Option<f32>, height: impl Fn(Vec3) -> f32) -> Result<Option<Vec<u8>>> {
        let (runways, white) = self.runway_layers();
        self.hold_points();
        let asphalt = union(&self.asphalt);
        let concrete = union(&self.concrete).difference(&asphalt);
        if asphalt.0.is_empty() && concrete.0.is_empty() {
            return Ok(None);
        }
        let paved = asphalt.union(&concrete);
        let yellow = union(&self.yellow)
            .intersection(&paved)
            .difference(&runways);
        let [_, _, _, paving, paint, _] = aeroway_profile::evaluate([0.; 5]);
        let mut mesh = streets::Pavement::default();
        for (layer, finish, color, lift) in [
            (asphalt, Some(Finish::Asphalt), streets::ASPHALT, paving),
            (concrete, Some(Finish::Concrete), streets::SLAB, paving),
            (white, None, streets::EDGE, paint),
            (yellow, None, streets::YELLOW, paint),
        ] {
            for poly in layer {
                drape(&poly, step, lift as f32, &height, |face| {
                    mesh.ground_triangle(finish, color, face)
                })?;
            }
        }
        Ok(Some(mesh.ground_glb("Aeroways")?))
    }
}

fn drape(
    poly: &Polygon,
    step: Option<f32>,
    lift: f32,
    height: &impl Fn(Vec3) -> f32,
    mut emit: impl FnMut([[f32; 3]; 3]),
) -> Result<()> {
    let mut points = crate::geometry::ring(poly.exterior());
    let mut holes = Vec::new();
    for hole in poly.interiors() {
        holes.push(points.len());
        points.extend(crate::geometry::ring(hole));
    }
    let indices = earcutr::earcut(points.as_flattened(), &holes, 2)?;
    let mut write = |[a, b, c]: [Vec3; 3]| {
        let area = (b - a).cross(c - a).z;
        if area.abs() > 1e-8 {
            let face = if area > 0. { [a, b, c] } else { [a, c, b] };
            emit(face.map(|p| p.to_array()));
        }
    };
    for face in indices.as_chunks::<3>().0 {
        let tri = face.map(|i| Vec3::new(points[i][0], points[i][1], lift));
        if let Some(step) = step {
            streets::partition(&tri, step, height, &mut write);
        } else {
            write(tri.map(|p| p + Vec3::Z * height(p)));
        }
    }
    Ok(())
}

pub(super) fn export(
    path: &Path,
    out: &Path,
    grid: &Heights,
    stems: &mut Vec<[f32; 5]>,
) -> Result<()> {
    let data: Collection = serde_json::from_slice(&fs::read(path)?)?;
    let mut plan = Plan::default();
    for feature in data.features {
        plan.add(feature)?;
    }
    plan.clear_trees(stems);
    if let Some(bytes) = plan.draw(Some(grid.step()), |p| grid.at(p.x, -p.y))? {
        fs::write(out, bytes)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::preview::glb;
    use geo::{Area, Rect};
    use serde_json::json;

    #[test]
    fn crowns_clear_runways_and_taxiways_without_erasing_the_surroundings() {
        let mut plan = Plan::default();
        let axis = Axis::new(DVec2::ZERO, DVec2::new(700., 0.), 30.).unwrap();
        plan.runway(axis, &json!({"ref":"09/27"}), None, false);
        plan.pave(Rect::new([20., 100.], [140., 130.]).to_polygon(), true);
        plan.pave(Rect::new([310., 100.], [520., 115.]).to_polygon(), false);
        let tree = |x, y| [x, y, 180., 4., 11.];
        let retained = [
            tree(350., 51.),
            tree(100., 138.),
            tree(250., 104.),
            tree(530., 120.),
        ];
        let mut stems = vec![
            tree(350., 0.),
            tree(100., 47.),
            tree(-25., 0.),
            tree(100., 120.),
            tree(143., 130.),
            tree(310., 96.),
            tree(500., 110.),
        ];
        stems.extend(retained);
        plan.clear_trees(&mut stems);
        assert_eq!(stems, retained);
    }

    #[test]
    fn numbering_faces_the_approach_regardless_of_map_direction() {
        let mut runway = Axis::new(DVec2::ZERO, DVec2::new(-940., -815.), 30.48).unwrap();
        let tags = json!({"ref": "05L/23R"});
        let labels = runway.approaches(&tags);
        assert_eq!(labels, [End::read("23R"), End::read("05L")]);
        let mut reverse = runway.reversed();
        assert_eq!(reverse.approaches(&tags), [labels[1], labels[0]]);
        assert_eq!(
            labels[1].unwrap().glyphs().collect::<Vec<_>>(),
            [(-1., 0), (1., 5), (0., 10)]
        );
        let mut paint = Vec::new();
        let [detailed, ..] = runway_marking::evaluate([runway.span, runway.width, 0.]);
        assert_eq!(detailed, 0.);
        runway.paint(labels[0], detailed, &mut paint);
        reverse.paint(labels[1], detailed, &mut paint);
        let field = runway.rectangle(runway.span / 2., 0., runway.span, runway.width);
        let stripes = union(&paint);
        assert!(stripes.unsigned_area() > 0.2 * runway.span);
        let center = runway.rectangle(runway.span / 2., 0., runway.span, 16.);
        assert!(stripes.difference(&center).unsigned_area() < 0.01);
        assert!(stripes.difference(&field).unsigned_area() < 0.01);
    }

    #[test]
    fn crossing_keeps_only_primary_markings_in_either_input_order() {
        let main = Axis::new(DVec2::new(-1030., 0.), DVec2::new(1030., 0.), 45.).unwrap();
        let cross = Axis::new(DVec2::new(-200., -600.), DVec2::new(200., 600.), 30.).unwrap();
        let tags = json!({"ref":"09/27","length":1980});
        let mut one = Plan::default();
        one.runway(main, &tags, None, false);
        let (field, marks) = one.runway_layers();
        // Physical pavement includes two inferred 40 m overruns.
        assert!(marks.bounding_rect().unwrap().min().x >= -990.01);
        assert!(marks.unsigned_area() > 7000.);
        let mut two = Plan::default();
        two.runway(cross, &Value::Null, None, false);
        let (_, secondary) = two.runway_layers();
        assert!(secondary.intersection(&field).unsigned_area() > 1.);
        two.runway(main, &tags, None, false);
        let (_, combined) = two.runway_layers();
        assert!(combined.difference(&marks).unsigned_area() > 100.);
        assert!(combined.intersection(&field).xor(&marks).unsigned_area() < 0.01);
        one.runway(cross, &Value::Null, None, false);
        assert_eq!(combined, one.runway_layers().1);
    }

    #[test]
    fn paint_crosses_the_same_lattice_edges_as_a_sloping_apron() -> Result<()> {
        let apron = Rect::new([-25., -18.], [23., 41.]).to_polygon();
        let island = Rect::new([-8., -7.], [4., 8.]).to_polygon();
        let slab = apron.difference(&island);
        let ground = |p: Vec3| 201. + 0.1 * p.x.abs() + 0.4 * (p.x + p.y - 6.).abs();
        let mut area = 0.;
        drape(&slab.0[0], Some(3.), 0.067, &ground, |tri| {
            let [a, b, c] = tri.map(Vec3::from);
            let t = (b - a).cross(c - a).z * 0.5;
            assert!(t > 0.);
            area += t;
            let center = (a + b + c) / 3.;
            assert!((center.z - ground(center) - 0.067).abs() < 0.0001);
        })?;
        assert!((f64::from(area) - slab.unsigned_area()).abs() < 0.01);
        Ok(())
    }

    #[test]
    fn mapped_surfaces_share_pbr_and_receive_only_roles() -> Result<()> {
        let mut plan = Plan::default();
        for (properties, geometry) in [
            (
                json!({"aeroway":"runway","ref":"09/27","width":"100 ft"}),
                Geometry::LineString(vec![[-86.941, 40.41], [-86.935, 40.41]]),
            ),
            (
                json!({"aeroway":"taxiway"}),
                Geometry::LineString(vec![[-86.938, 40.41], [-86.938, 40.411]]),
            ),
            (
                json!({"aeroway":"holding_position"}),
                Geometry::Point([-86.938, 40.4104]),
            ),
            (
                json!({"aeroway":"apron"}),
                Geometry::MultiPolygon(vec![vec![vec![
                    [-86.939, 40.411],
                    [-86.937, 40.411],
                    [-86.937, 40.412],
                    [-86.939, 40.412],
                ]]]),
            ),
        ] {
            plan.add(Feature {
                properties,
                geometry,
            })?;
        }
        assert!((plan.runways[0].axis.width - 30.48).abs() < 1e-6);
        let n = plan.yellow.len();
        plan.hold_points();
        assert!(plan.yellow.len() > n + 2);
        plan.stops.clear();
        let bytes = plan.draw(Some(6.), |_| 200.)?.unwrap();
        let (doc, _) = glb::decode(&bytes)?;
        let mats = doc["materials"].as_array().unwrap();
        assert_eq!(mats.len(), 3);
        assert!(
            mats.iter()
                .all(|m| m["extras"] == json!({"castsShadow":false,"receivesShadow":true}))
        );
        assert!(
            mats[..2]
                .iter()
                .all(|m| m["normalTexture"]["index"].is_number())
        );
        let primitives = &doc["meshes"][0]["primitives"];
        let bounds = |i: usize| {
            &doc["accessors"][primitives[i]["attributes"]["POSITION"].as_u64().unwrap() as usize]
        };
        assert!(bounds(2)["min"][1].as_f64() > bounds(0)["max"][1].as_f64());
        assert!(Plan::default().draw(Some(6.), |_| 200.)?.is_none());
        Ok(())
    }
}
