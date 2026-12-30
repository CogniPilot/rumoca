//! Overpass way geometry to the same compact recipes and collision proxies
//! used by the surveyed districts. Ownership is by footprint centroid.
mod civic;
use super::{Input, Model, airside::Pavement, proxy};
use crate::geodata::Raster;
use crate::preview::bay::{Chart, Map, Way};
use anyhow::{Result, ensure};
use geo::{
    Area, Centroid, Closest, ClosestPoint, LineString, MinimumRotatedRect, MultiLineString, Orient,
    Polygon, Validation, orient::Direction,
};
use sha2::{Digest, Sha256};
use std::{fs, path::PathBuf};

#[derive(clap::Args)]
pub(crate) struct Options {
    /// Overpass out geom JSON with closed building ways and optional roads and aeroways.
    #[arg(long)]
    input: PathBuf,
    #[arg(long, allow_negative_numbers = true)]
    latitude: f64,
    #[arg(long, allow_negative_numbers = true)]
    longitude: f64,
    /// Optional north-up DEM, {west,south,step,side,heights}, in projected metres.
    #[arg(long)]
    heights: Option<PathBuf>,
    /// Output JSON array, passed as bytes without parsing to CityBuilder.
    #[arg(long)]
    output: PathBuf,
    /// Optional JSON array of oriented collision boxes in east, north, up metres.
    #[arg(long, requires = "weights")]
    obstacles: Option<PathBuf>,
    /// Optional mapped storefront GLB. Empty if no named public frontage matched.
    #[arg(long, requires = "obstacles")]
    signs: Option<PathBuf>,
    #[arg(long)]
    weights: Option<PathBuf>,
}

fn way_seed(id: u64) -> u64 {
    let digest = Sha256::digest(format!("way/{id}"));
    u64::from_le_bytes(digest[..8].try_into().expect("eight bytes from SHA256"))
}

impl Raster {
    fn owned(&self, east: f64, north: f64) -> Option<f32> {
        let x = (east - self.west) / self.step;
        let y = (-north - self.south) / self.step;
        let limit = (self.side - 1) as f64;
        if !(0.0..limit).contains(&x) || !(0.0..limit).contains(&y) {
            return None;
        }
        Some(self.sample(east, -north))
    }
}

fn measurement(text: &str) -> Option<f64> {
    let unit = text.trim();
    let (number, scale) =
        if let Some(feet) = unit.strip_suffix("ft").or_else(|| unit.strip_suffix('\'')) {
            (feet, 0.3048)
        } else {
            (unit.trim_end_matches('m'), 1.)
        };
    let metres = number.trim().parse::<f64>().ok()? * scale;
    (0.0..=1200.).contains(&metres).then_some(metres)
}

pub(crate) fn hints(way: &Way) -> [f64; 3] {
    let value = |k: &str| way.tags.get(k).and_then(|s| measurement(s));
    let height = value("height")
        .or_else(|| value("building:height"))
        .unwrap_or_default();
    let levels = value("building:levels")
        .filter(|&v| v <= 300.)
        .unwrap_or_default();
    let flat = way.tags.get("roof:shape").is_some_and(|v| v == "flat");
    let rise = value("roof:height").unwrap_or(if flat { 0. } else { -1. });
    [height, levels, rise]
}

fn parking_structure(way: &Way) -> bool {
    let tag = |key: &str| way.tags.get(key).map(String::as_str).unwrap_or_default();
    match tag("parking") {
        "multi-storey" => true,
        "surface" | "underground" | "rooftop" | "street_side" | "lane" | "carports" => false,
        _ => {
            tag("building") == "parking"
                || (tag("amenity") == "parking"
                    && matches!(tag("building"), "yes" | "garage" | "garages"))
        }
    }
}

fn ring(chart: Chart, way: &Way) -> LineString {
    LineString::from(
        way.geometry
            .iter()
            .map(|p| chart.local(p))
            .collect::<Vec<_>>(),
    )
}

struct Context {
    chart: Chart,
    heights: Option<Raster>,
    pavement: Pavement,
    streets: MultiLineString,
}

impl Context {
    fn survey(&mut self, way: &Way) {
        if way.geometry.len() < 2 {
            return;
        }
        if way.tags.contains_key("highway") {
            self.streets.0.push(ring(self.chart, way));
        }
        let Some(role) = way.tags.get("aeroway") else {
            return;
        };
        let points: Vec<_> = way
            .geometry
            .iter()
            .map(|p| self.chart.local(p).map(|v| v as f32))
            .collect();
        match role.as_str() {
            "taxiway" => self.pavement.taxis.push(points.into()),
            "apron" if points.len() >= 4 && points.first() == points.last() => self
                .pavement
                .aprons
                .push(Polygon::new(points.into(), vec![])),
            _ => (),
        }
    }

    fn parcel(&self, way: &Way, courts: &[civic::Court]) -> Option<Input> {
        if way.geometry.len() < 4 || way.geometry.len() > 8193 {
            return None;
        }
        let line = ring(self.chart, way);
        if line.0.first() != line.0.last() {
            return None;
        }
        let poly = Polygon::new(line, vec![]).orient(Direction::Default);
        let center = poly.centroid()?;
        let (x, y) = center.x_y();
        let base = match &self.heights {
            Some(grid) => grid.owned(x, y)?,
            None => 0.,
        };
        let area = poly.unsigned_area();
        if area < 10. || !poly.is_valid() || courts.iter().any(|c| c.includes(area, center)) {
            return None;
        }
        let rect = poly.minimum_rotated_rect()?;
        let mut sides: Vec<_> = rect
            .exterior()
            .lines()
            .map(|l| l.dx().hypot(l.dy()))
            .collect();
        sides.sort_by(f64::total_cmp);
        let (width, length) = (*sides.first()?, *sides.last()?);
        if width < 2. {
            return None;
        }
        let mut features = [0.; 16];
        features[..4].copy_from_slice(&[
            1.,
            area.ln(),
            (length / width).ln(),
            area / (width * length),
        ]);
        let street = match self.streets.closest_point(&center) {
            Closest::SinglePoint(p) => Some([p.x() as f32, p.y() as f32]),
            _ => None,
        };
        let seed = way_seed(way.id);
        let block = Sha256::digest(format!(
            "block/{}/{}",
            (x / 150.).floor() as i64,
            (y / 150.).floor() as i64
        ));
        let shade = 0.16 + 0.14 * f32::from(seed.to_le_bytes()[4]) / 255.;
        let mapped = hints(way);
        let garage = if parking_structure(way) {
            let levels = way
                .tags
                .get("parking:levels")
                .and_then(|s| measurement(s))
                .unwrap_or(mapped[1]);
            crate::bake::garage::mapped(&poly, mapped[0], levels, |east, north| {
                self.heights
                    .as_ref()
                    .map_or(0., |grid| grid.sample(east, -north).into())
            })
        } else {
            None
        };
        let mut parcel = Input {
            proxy: None,
            program: crate::bake::labels::program(&way.tags),
            mapped: Some(mapped),
            garage,
            court: courts.iter().find(|c| c.id == way.id).map(|c| c.profile),
            seed,
            district: [block[0], block[1]],
            area,
            outline: crate::geometry::ring(poly.exterior()),
            holes: vec![],
            street,
            base,
            roof: [shade, shade * 0.96, shade * 0.91],
            features,
        };
        self.pavement.classify(&mut parcel, &way.tags);
        Some(parcel)
    }

    fn generate(mut self, mut map: Map) -> Result<Vec<Input>> {
        map.elements
            .retain(|e| e.kind == "way" || e.kind.is_empty());
        map.elements.sort_by_key(|w| w.id);
        map.elements.dedup_by_key(|w| w.id);
        let courts: Vec<_> = map
            .elements
            .iter()
            .filter_map(|w| civic::Court::fit(self.chart, w))
            .collect();
        for way in &map.elements {
            self.survey(way);
        }
        let mut inputs: Vec<_> = map
            .elements
            .iter()
            .filter(|w| {
                w.tags.get("building").is_some_and(|k| k != "no")
                    || parking_structure(w)
                    || courts.iter().any(|c| c.id == w.id)
            })
            .filter_map(|w| self.parcel(w, &courts))
            .collect();
        crate::parcel::fit_page(&mut inputs);
        Ok(inputs)
    }
}

impl Options {
    pub(crate) fn write(self) -> Result<()> {
        ensure!(
            self.latitude.abs() < 90. && self.longitude.abs() <= 180.,
            "Invalid parcel origin"
        );
        let heights: Option<Raster> = self
            .heights
            .map(|p| -> Result<_> { Ok(serde_json::from_slice(&fs::read(p)?)?) })
            .transpose()?;
        if let Some(grid) = &heights {
            grid.check()?;
        }
        let context = Context {
            chart: Chart::new(self.latitude, self.longitude),
            heights,
            pavement: Pavement::default(),
            streets: MultiLineString(vec![]),
        };
        let source = serde_json::from_slice(&fs::read(self.input)?)?;
        let labels = self.signs.map(|path| {
            (
                path,
                crate::preview::signs::Mapped::read(&source, context.chart, way_seed),
            )
        });
        let mut inputs = context.generate(source)?;
        if let (Some(file), Some(weights)) = (self.obstacles, self.weights) {
            ensure!(file != self.output, "Obstacle and recipe paths must differ");
            let model = Model::decode(&fs::read(weights)?)?;
            let mut rows = Vec::new();
            for input in &mut inputs {
                if let Some(garage) = input.garage {
                    garage.obstacles(&mut rows)?;
                } else if let Some(profile) = input.court {
                    civic::obstacles(&mut rows, proxy(input, &model)?, input.base, profile);
                } else {
                    input.proxy = Some(rows.len());
                    rows.push(proxy(input, &model)?);
                }
            }
            if let Some((path, names)) = labels {
                ensure!(
                    path != file && path != self.output,
                    "Sign, obstacle and recipe paths must differ"
                );
                fs::write(path, names.build(&inputs, &model, &mut rows)?)?;
            }
            fs::write(file, serde_json::to_vec(&rows)?)?;
        }
        fs::write(self.output, serde_json::to_vec(&inputs)?)?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn mapped_parking_opens_an_entrance_and_fits_decks_instead_of_a_solid_box() {
        let generate = |tags| {
            let way = json!({"type":"way","id":7,"tags":tags,
                "geometry":[{"lat":0.,"lon":0.},{"lat":0.,"lon":0.00078},
                    {"lat":0.00032,"lon":0.00078},{"lat":0.00032,"lon":0.},{"lat":0.,"lon":0.}]});
            let context = Context {
                chart: Chart::new(0., 0.),
                heights: None,
                pavement: Pavement::default(),
                streets: MultiLineString(vec![]),
            };
            let map = serde_json::from_value(json!({"elements":[way]})).unwrap();
            context.generate(map).unwrap()
        };
        let parcel = generate(json!({"building":"parking","parking:levels":"5"}));
        let frame = parcel[0].garage.unwrap();
        let plan = frame.plan().unwrap();
        assert_eq!(plan.levels, 5.);
        let mut boxes = Vec::new();
        frame.obstacles(&mut boxes).unwrap();
        let blocked = |x, z| {
            let p = frame.point(x, plan.entry, z);
            boxes.iter().any(|row| {
                let [e, n, h, dx, dy, dz, yaw] = row.map(f64::from);
                let direction = glam::DVec2::from_angle(yaw);
                let delta = p.truncate() - glam::DVec2::new(e, n);
                direction.dot(delta).abs() < dx
                    && direction.perp_dot(delta).abs() < dy
                    && (p.z - h).abs() < dz
            })
        };
        assert!(blocked(3., -0.05));
        assert!(!blocked(0., 1.2) && !blocked(3., 1.2));
        assert!(blocked(3., plan.pitch - 0.05));
        assert!(
            generate(json!({"parking":"multi-storey"}))[0]
                .garage
                .is_some()
        );
        for kind in ["surface", "underground"] {
            assert!(
                generate(json!({"parking":kind,"amenity":"parking","building":"yes"}))[0]
                    .garage
                    .is_none()
            );
        }
    }

    #[test]
    fn centroid_sample_interpolates_and_assigns_each_seam_once() {
        let mut grid = Raster {
            west: -1.,
            south: -1.,
            step: 2.,
            side: 2,
            heights: vec![10., 12., 14., 16.],
        };
        assert_eq!(grid.owned(0., 0.), Some(13.));
        assert_eq!(grid.owned(-1., 1.), Some(10.));
        assert_eq!(grid.owned(1., 0.), None);
        assert_eq!(grid.owned(0., -1.), None);
        assert_eq!(grid.sample(1., 1.), 16.);
        assert_eq!(grid.sample(-2., 2.), 14.);
        grid.west += 2.;
        assert_eq!(grid.owned(1., 0.), Some(12.));
        grid.heights[1] = 40.;
        assert_eq!(grid.sample(2., 0.), 13.);
    }
    #[test]
    fn mixed_overpass_response_preserves_tags_and_deduplicates_ways() {
        let way = serde_json::json!({"type":"way","id":3,"tags":{"height":"100 ft","building":"yes","roof:shape":"flat"},
            "geometry":[{"lat":0.,"lon":0.},{"lat":0.,"lon":0.001},{"lat":0.001,"lon":0.001},
                {"lat":0.001,"lon":0.},{"lat":0.,"lon":0.}]});
        let map = serde_json::from_value(
            serde_json::json!({"elements":[way,{"type":"node","id":3},way]}),
        )
        .unwrap();
        let context = Context {
            chart: Chart::new(0., 0.),
            heights: None,
            pavement: Pavement::default(),
            streets: MultiLineString(vec![]),
        };
        let results = context.generate(map).unwrap();
        assert_eq!(results.len(), 1);
        let p = &results[0];
        let [m, _, rise] = p.mapped.unwrap();
        assert!((m - 30.48).abs() < 1e-7);
        assert_eq!(rise, 0.);
        assert!((p.area - 12392.).abs() < 1.);
        assert_eq!(
            crate::rules::mapped_roof::evaluate([5., 4., m, 0., rise]),
            [m, m]
        );
    }
}
