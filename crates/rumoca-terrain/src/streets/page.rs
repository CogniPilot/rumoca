//! Stream one rectangle of roads from mapped axes on the landscape lattice.
use super::{Crossings, Elevation, Kind, Layer, Mesh, Roadway, Span, subdivide};
use crate::{
    geodata::{Chart, Map, Raster, Way},
    mesh,
};
use anyhow::{Result, ensure};
use glam::{Vec2, Vec3};
use serde_json::json;
#[derive(serde::Deserialize)]
pub(crate) struct Recipe {
    pub(crate) latitude: f64,
    pub(crate) longitude: f64,
    pub(crate) map: Map,
    pub(crate) grid: Raster,
}
impl Recipe {
    pub(crate) fn generate(self) -> Result<Vec<u8>> {
        self.level(true)
    }

    pub(crate) fn level(self, detailed: bool) -> Result<Vec<u8>> {
        ensure!(
            self.latitude.abs() < 90. && self.longitude.abs() <= 180.,
            "Invalid road origin"
        );
        draw(
            self.map,
            Chart::new(self.latitude, self.longitude),
            &self.grid,
            detailed,
        )
    }
}
impl Elevation for Raster {
    fn at(&self, x: f32, z: f32) -> f32 {
        self.sample(x.into(), z.into())
    }

    fn owns(&self, face: [Vec3; 3]) -> bool {
        // The draper already partitions at each lattice line, including all
        // four page boundaries. Use half-open ownership for vertical faces.
        let range = self.step * (self.side - 1) as f64 * 3.;
        let sum = face.into_iter().map(|p| p.as_dvec3()).sum::<glam::DVec3>();
        (0.0..range).contains(&(sum.x - 3. * self.west))
            && (0.0..range).contains(&(-sum.y - 3. * self.south))
    }
}

fn mapped_width(text: &str) -> f64 {
    text.trim_end_matches('m')
        .trim()
        .parse::<f64>()
        .ok()
        .filter(|w| w.is_finite())
        .unwrap_or(0.)
}

pub(super) fn centerline(way: &Way, chart: Chart) -> Result<Vec<Vec2>> {
    let mut points = way
        .geometry
        .iter()
        .map(|p| {
            let [east, north] = chart.local(p);
            Vec2::new(east as f32, north as f32)
        })
        .collect::<Vec<_>>();
    points.dedup_by(|a, b| a.distance_squared(*b) < 0.0001);
    ensure!(
        points.array_windows().all(|[a, b]| a.distance(*b) < 10000.),
        "Invalid road segment in page"
    );
    Ok(points)
}

// Paths share the ground lattice. They can locate pedestrian crossings,
// but never generate a traffic lane or a vehicle route.
fn path(
    way: &Way,
    chart: Chart,
    detailed: bool,
    layer: &mut Layer<'_>,
    crossings: Option<&mut Crossings>,
) -> Result<()> {
    let tag = |name: &str| way.tags.get(name).map_or("", String::as_str);
    let kind = match tag("highway") {
        "footway" => 0.,
        "cycleway" => 1.,
        "pedestrian" => 2.,
        "path" => 3.,
        "steps" => 4.,
        _ => return Ok(()),
    };
    if ["bridge", "tunnel", "area"]
        .iter()
        .any(|k| !matches!(tag(k), "" | "no" | "false" | "0"))
    {
        return Ok(());
    }
    let surface = match tag("surface") {
        "paved" => 1.,
        "asphalt" => 2.,
        "concrete" | "paving_stones" | "cobblestone" => 3.,
        "unpaved" | "dirt" | "earth" | "ground" | "gravel" | "compacted" | "fine_gravel" => 4.,
        _ => 0.,
    };
    let oneway = matches!(tag("oneway"), "1" | "-1" | "yes" | "true");
    let [half, lift, asphalt, r, g, b] = crate::rules::road_path::evaluate([
        kind,
        mapped_width(tag("width")),
        oneway.into(),
        surface,
        super::dimensions().pavement_height.into(),
    ])
    .map(|n| n as f32);
    let points = centerline(way, chart)?;
    if let Some(crossings) =
        crossings.filter(|_| kind <= 2. && !matches!(tag("crossing"), "no" | "unmarked"))
    {
        crossings.record_path(&points, tag("layer").parse().unwrap_or(0));
    }
    if detailed && kind == 4. && super::steps::draw(layer, way, &points, half, lift, [r, g, b]) {
        return Ok(());
    }
    let closed = points.len() > 3 && points.first() == points.last();
    let mut previous = None;
    for (i, &point) in points.iter().enumerate() {
        let j = if closed && i == 0 {
            points.len() - 2
        } else {
            i.saturating_sub(1)
        };
        let k = if i + 1 < points.len() {
            i + 1
        } else if closed {
            1
        } else {
            i
        };
        let before = (point - points[j]).normalize_or_zero();
        let after = (points[k] - point).normalize_or_zero();
        let side = super::join(
            if j == i { after } else { before },
            if k == i { before } else { after },
        ) * half;
        let left = (point + side).extend(lift).to_array();
        let right = (point - side).extend(lift).to_array();
        if let Some((prev_right, prev_left)) = previous {
            let material = if !detailed {
                super::Material::Plain
            } else if asphalt > 0. {
                super::Material::Asphalt
            } else {
                super::Material::Concrete
            };
            layer.band(material, [r, g, b], [prev_right, right], [prev_left, left]);
        }
        previous = Some((right, left));
    }
    Ok(())
}

pub(crate) fn road(way: &Way, id: usize) -> Option<Roadway> {
    let tag = |name| way.tags.get(name).map_or("", String::as_str);
    if tag("tunnel") == "yes" || tag("area") == "yes" {
        return None;
    }
    let kind = match tag("highway") {
        "motorway" | "trunk" => Kind::Motorway,
        "primary" | "secondary" | "tertiary" => Kind::Main,
        "residential" | "living_street" | "unclassified" => Kind::Residential,
        "service" => Kind::Alley,
        label if label.ends_with("_link") => Kind::Ramp,
        _ => return None,
    };
    let oneway = match tag("oneway") {
        "" => {
            tag("junction") == "roundabout"
                || matches!(tag("highway"), "motorway" | "motorway_link")
        }
        t => matches!(t, "yes" | "true" | "1" | "-1"),
    };
    let bridge = tag("bridge") == "yes";
    let level = tag("layer").parse().unwrap_or(i32::from(bridge));
    let lanes = tag("lanes").parse::<u8>().unwrap_or(0).min(8);
    let width = mapped_width(tag("width"));
    let [count, half] = crate::rules::road_section::evaluate([
        kind.profile_code(),
        oneway.into(),
        lanes.into(),
        width.clamp(0., 32.),
    ]);
    Some(Roadway {
        kind,
        id,
        oneway,
        bridge,
        level,
        lanes: count as usize,
        width: half as f32,
    })
}

// The endpoints can be outside the requested page. Both neighbours use the
// same two terrain cells to avoid a step at the page boundary.
fn raise_deck(spans: &mut [Span], banks: Option<&[Raster; 2]>, reversed: bool) -> Result<()> {
    let (Some(first), Some(last)) = (spans.first(), spans.last()) else {
        return Ok(());
    };
    let length = last.distance + last.a.p.distance(last.b.p);
    let layer = first.road.level;
    let [h0, h1] = if let Some(banks) = banks {
        let sample = |i: usize, p: Vec2| -> Result<f32> {
            let grid = &banks[i ^ usize::from(reversed)];
            grid.check()?;
            Ok(grid.at(p.x, -p.y))
        };
        [sample(0, first.a.p)?, sample(1, last.b.p)?]
    } else {
        [first.a.ground, last.b.ground]
    };
    let height = |d: f32, ground: f32| {
        crate::rules::road_mapped_deck::evaluate([
            length.into(),
            d.into(),
            h0.into(),
            h1.into(),
            ground.into(),
            layer.into(),
        ])[0] as f32
    };
    let mut prev = h0;
    for s in spans {
        s.a.grade = Some(prev);
        prev = height(s.distance + s.a.p.distance(s.b.p), s.b.ground);
        s.b.grade = Some(prev);
    }
    Ok(())
}

#[cfg(terrain_survey)]
pub(crate) fn spans(mut map: Map, chart: Chart, grid: &Raster) -> Result<Vec<Span>> {
    map.elements.sort_by_key(|way| way.id);
    sorted_spans(&map, chart, grid)
}

pub(crate) fn sorted_spans(map: &Map, chart: Chart, grid: &Raster) -> Result<Vec<Span>> {
    let mut spans = Vec::new();
    for (id, way) in map.elements.iter().enumerate() {
        let Some(road) = road(way, id) else { continue };
        let mut points = centerline(way, chart)?
            .into_iter()
            .map(|p| (p, 0.))
            .collect::<Vec<_>>();
        let reversed = way.tags.get("oneway").is_some_and(|t| t == "-1");
        if reversed {
            points.reverse();
        }
        let start = spans.len();
        subdivide(road, &points, None, grid, f32::INFINITY, &mut spans);
        if road.bridge {
            raise_deck(&mut spans[start..], way.abutments.as_ref(), reversed)?;
        }
    }
    // Keep neighbouring sections for the intersection and sidewalk tests.
    let corner = Vec2::new(grid.west as f32, grid.south as f32);
    let side = (grid.side - 1) as f32 * grid.step as f32;
    spans.retain(|s| {
        let p = s.a.p.midpoint(s.b.p) * Vec2::new(1., -1.) - corner;
        s.road.bridge || (p.min_element() >= -48. && p.max_element() <= side + 48.)
    });
    super::decks::weld(&mut spans);
    Ok(spans)
}

fn draw(mut map: Map, chart: Chart, grid: &Raster, detailed: bool) -> Result<Vec<u8>> {
    grid.check()?;
    ensure!(
        [grid.west, grid.south]
            .into_iter()
            .all(|p| (p / grid.step).fract() == 0.),
        "Street page must align with ground lattice"
    );
    let mut mesh = Mesh::default();
    let mut layer = Layer {
        mesh: &mut mesh,
        step: grid.step as f32,
        ground: Some(grid),
    };
    map.elements.sort_by_key(|way| way.id);
    let spans = sorted_spans(&map, chart, grid)?;
    super::amenities::Survey::read(&map, chart, &spans)?.draw(&mut layer, detailed);
    let bridges = spans.iter().any(|s| !s.draped());
    let mut crossings = (detailed || bridges).then(|| Crossings::new(&spans));
    if let Some(crossings) = &mut crossings {
        crossings.1.configure(&map, &spans);
    }
    for way in &map.elements {
        path(
            way,
            chart,
            detailed,
            &mut layer,
            crossings.as_mut().filter(|_| detailed),
        )?;
    }
    for span in &spans {
        // Distance starts at the source vector line, independent of page bounds.
        if !span.draped() && !grid.owns([span.a.p.midpoint(span.b.p).extend(0.); 3]) {
            continue;
        }
        layer.ground = if span.draped() { Some(grid) } else { None };
        if let Some(crossings) = crossings.as_ref().filter(|_| detailed || !span.draped()) {
            span.draw(grid, crossings, &mut layer, span.distance);
        } else {
            let width = span.road.width;
            layer.band(
                super::Material::Plain,
                super::ASPHALT,
                span.line(grid, -width),
                span.line(grid, width),
            );
        }
    }
    if let Some(crossings) = crossings.as_ref().filter(|_| bridges) {
        super::supports::draw(&mut mesh, &spans, crossings, grid);
    }
    if mesh.footprints().next().is_none() {
        let mut empty = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{}]});
        return mesh::encode(&mut empty, &[]);
    }
    mesh.ground_glb("Estimated street surfaces")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::preview::glb;

    fn grid(west: f64) -> Raster {
        Raster {
            west,
            south: 0.,
            side: 3,
            step: 32.,
            heights: (0..9).map(|i| (i / 3) as f32).collect(),
        }
    }

    fn map(class: &str) -> Map {
        serde_json::from_value(json!({"elements":[{
            "id":7,"type":"way","tags":{"highway":class},
            "geometry":[{"lat":-0.0003,"lon":-0.001},{"lat":-0.0003,"lon":0.001}]
        }]}))
        .unwrap()
    }

    #[test]
    fn street_widths_and_lane_counts_come_from_the_shared_section() {
        let section = |name| road(&map(name).elements[0], 0).unwrap();
        let service = section("service");
        let freeway = section("motorway");
        assert_eq!(service.lanes, 1);
        assert!(service.width < section("residential").width);
        assert!(freeway.width > section("primary").width);
        assert!(freeway.oneway);
        assert!(road(&map("footway").elements[0], 0).is_none());
    }

    #[test]
    fn mapped_bridge_has_clearance_and_matches_between_pages() -> Result<()> {
        let chart = Chart::new(0., 0.);
        let mut sections = vec![];
        for west in [-64., 0.] {
            let mut ways = map("primary");
            let way = &mut ways.elements[0];
            way.tags.insert("bridge".into(), "yes".into());
            way.tags.insert("oneway".into(), "-1".into());
            let mut left = grid(-128.);
            let mut right = grid(64.);
            left.heights.fill(2.);
            right.heights.fill(4.);
            way.abutments = Some([left, right]);
            let upper = spans(ways, chart, &grid(west))?;
            assert_eq!(upper[0].a.grade, Some(4.));
            assert_eq!(upper.last().unwrap().b.grade, Some(2.));
            let middle = &upper[upper.len() / 2];
            assert!(middle.a.height() > middle.a.ground + 5.5);
            assert!(upper.array_windows().all(|[a, b]| a.b.grade == b.a.grade));
            sections.push(upper.iter().map(|s| s.a.grade).collect::<Vec<_>>());
            assert!(
                spans(map("primary"), chart, &grid(west))?
                    .iter()
                    .all(Span::draped)
            );
        }
        assert_eq!(sections[0], sections[1]);
        Ok(())
    }

    #[test]
    fn matching_pages_meet_at_the_shared_lattice_edge() -> Result<()> {
        let chart = Chart::new(0., 0.);
        for (west, detailed) in [(-64., true), (0., true), (-64., false), (0., false)] {
            let glb = draw(map("primary"), chart, &grid(west), detailed)?;
            let (doc, _) = glb::decode(&glb)?;
            for primitive in doc["meshes"][0]["primitives"].as_array().unwrap() {
                let id = primitive["attributes"]["POSITION"].as_u64().unwrap() as usize;
                let position = &doc["accessors"][id];
                assert!((position["min"][0].as_f64().unwrap() - west).abs() < 0.001);
                assert!((position["max"][0].as_f64().unwrap() - west - 64.).abs() < 0.001);
            }
            assert_eq!(
                doc["materials"][0]["normalTexture"]["index"].is_number(),
                detailed
            );
        }
        let (empty, _) = glb::decode(&draw(map("platform"), chart, &grid(0.), true)?)?;
        assert!(empty.get("meshes").is_none());
        Ok(())
    }

    #[test]
    fn paths_are_draped_in_both_pages_without_lane_or_traffic_spans() -> Result<()> {
        let chart = Chart::new(0., 0.);
        for class in ["footway", "cycleway", "path", "steps", "pedestrian"] {
            assert!(spans(map(class), chart, &grid(0.))?.is_empty());
            for (west, detailed) in [(-64., true), (0., true), (0., false)] {
                let mut ways = map(class);
                ways.elements[0].tags.insert("width".into(), "2.5 m".into());
                let (doc, _) = glb::decode(&draw(ways, chart, &grid(west), detailed)?)?;
                let primitive = &doc["meshes"][0]["primitives"][0];
                let id = primitive["attributes"]["POSITION"].as_u64().unwrap() as usize;
                let position = &doc["accessors"][id];
                let min = |i: usize| position["min"][i].as_f64().unwrap();
                let max = |i: usize| position["max"][i].as_f64().unwrap();
                assert!((min(0) - west).abs() < 0.001 && (max(0) - west - 64.).abs() < 0.001);
                assert!((max(2) - min(2) - 2.5).abs() < 0.001);
                assert_eq!(
                    doc["materials"][0]["normalTexture"]["index"].is_number(),
                    detailed
                );
                if detailed {
                    let finish = if class == "cycleway" {
                        "Asphalt"
                    } else {
                        "Concrete"
                    };
                    assert_eq!(doc["materials"][0]["name"], finish);
                }
            }
        }
        Ok(())
    }

    #[test]
    fn separate_footbridges_and_tunnels_have_no_duplicate_ground_path() -> Result<()> {
        for role in ["bridge", "tunnel", "area"] {
            let mut ways = map("cycleway");
            ways.elements[0].tags.insert(role.into(), "yes".into());
            let (empty, _) = glb::decode(&draw(ways, Chart::new(0., 0.), &grid(0.), true)?)?;
            assert!(empty.get("meshes").is_none());
        }
        Ok(())
    }
}
