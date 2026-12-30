//! Retain identifiers, mapped building use and plan geometry. Neither pack's
//! existing height estimates should leak into the optical evaluation.
use anyhow::{Result, ensure};
use flate2::read::GzDecoder;
use geo::{
    BooleanOps, BoundingRect, Coord, Intersects, LineString, MapCoordsInPlace, Polygon, Rect,
    Validation,
};
use proj::Proj;
use serde::{Deserialize, de::IgnoredAny};
use std::{collections::BTreeMap, fs::File, path::PathBuf};

use crate::Site;

pub const TRAIN: Site = Site {
    name: "lafayette",
    year: 2018,
    bounds: [-9673000., 4925000., -9670600., 4927400.],
};
pub const TAPAWINGO: Site = Site {
    name: "tapawingo",
    year: 2018,
    bounds: [-9674440., 4925810., -9672040., 4928210.],
};

pub fn purdue(site: &Site) -> bool {
    site.name == TRAIN.name || site.name == TAPAWINGO.name
}
pub const HOLDOUT: Site = Site {
    name: "indianapolis",
    year: 2016,
    bounds: [-9590900., 4829900., -9588500., 4832300.],
};

pub fn source(site: &Site) -> PathBuf {
    let pack = if purdue(site) {
        "RumPakStd/Worlds/PurdueAirport"
    } else {
        "RumPakCities/Worlds/Indianapolis"
    };
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../modelica/packs")
        .join(pack)
        .join("Resources/Source")
}

/// WGS84 GeoJSON vertices in the Web Mercator frame of the survey.
pub fn mercator([lon, lat]: [f64; 2]) -> [f64; 2] {
    const R: f64 = 6378137.;
    [R * lon.to_radians(), R * lat.to_radians().tan().asinh()]
}

/// Reverse the Purdue pack's fixed WGS84 tangent scales before Web Mercator.
pub fn lafayette([east, north]: [f64; 2]) -> [f64; 2] {
    let r = 6378137.;
    let e2 = 0.00669437999014;
    let origin = 40.412875_f64.to_radians();
    let d = (1. - e2 * origin.sin().powi(2)).sqrt();
    let lon = (-86.939363_f64).to_radians() + east * d / (r * origin.cos());
    let lat = origin + north * d.powi(3) / (r * (1. - e2));
    [r * lon, r * lat.tan().asinh()]
}

type Rings = Vec<Vec<[f64; 2]>>;
#[derive(Deserialize)]
struct Purdue {
    buildings: Vec<(String, String, IgnoredAny, IgnoredAny, IgnoredAny, Rings)>,
}
#[derive(Deserialize)]
struct Row {
    attributes: Attr,
    geometry: Shape,
}
#[derive(Deserialize)]
struct Attr {
    #[serde(rename = "OBJECTID")]
    id: u64,
}
#[derive(Deserialize)]
struct Shape {
    rings: Rings,
}

pub struct Footprints {
    pub ids: Vec<String>,
    pub shapes: Vec<Polygon>,
    pub uses: Vec<Option<String>>,
}

fn polygon(rings: Rings, site: &Site, utm: Option<&Proj>) -> Result<Option<Polygon>> {
    let mut lines = Vec::new();
    for ring in rings {
        let mut points = Vec::with_capacity(ring.len());
        for pt in ring {
            let [x, y] = if let Some(projection) = utm {
                let (x, y) = projection.convert((pt[0], pt[1]))?;
                [x, y]
            } else {
                lafayette(pt)
            };
            if points.last() != Some(&Coord { x, y }) {
                points.push(Coord { x, y });
            }
        }
        lines.push(LineString(points));
    }
    let mut lines = lines.into_iter();
    let Some(outer) = lines.next() else {
        return Ok(None);
    };
    let poly = Polygon::new(outer, lines.collect());
    let [w, s, e, n] = site.bounds;
    let bounds = Rect::new([w, s], [e, n]);
    Ok(
        (poly.bounding_rect().is_some_and(|b| b.intersects(&bounds)) && poly.is_valid())
            .then_some(poly),
    )
}

// Keep complete survey rows and their order intact. A concave building can
// leave more than one visible part when clipped at the survey boundary.
fn insert(
    index: &mut BTreeMap<String, (Polygon, Option<String>)>,
    site: &Site,
    key: String,
    poly: Polygon,
    usage: Option<String>,
) -> Result<()> {
    let [w, s, e, n] = site.bounds;
    if poly
        .exterior()
        .0
        .iter()
        .all(|p| (w..=e).contains(&p.x) && (s..=n).contains(&p.y))
    {
        ensure!(
            index.insert(key, (poly, usage)).is_none(),
            "duplicate footprint"
        );
        return Ok(());
    }
    let bounds = Rect::new([w, s], [e, n]).to_polygon();
    for (i, mut part) in poly.intersection(&bounds).into_iter().enumerate() {
        // Snap the overlay's sub-millimetre rounding to the exact edge.
        let snap = |a: f64, lo: f64, hi: f64| {
            if a <= lo + 0.0001 {
                lo
            } else if a >= hi - 0.0001 {
                hi
            } else {
                a
            }
        };
        part.map_coords_in_place(|p| Coord {
            x: snap(p.x, w, e),
            y: snap(p.y, s, n),
        });
        if part.is_valid() {
            let id = format!("{key}:edge:{i}");
            ensure!(
                index.insert(id, (part, usage.clone())).is_none(),
                "duplicate edge footprint"
            );
        }
    }
    Ok(())
}

pub fn indy_projection() -> Result<Proj> {
    Ok(Proj::new_known_crs("EPSG:26916", "EPSG:3857", None)?)
}

pub fn read_gzip<T: serde::de::DeserializeOwned>(site: &Site, name: &str) -> Result<T> {
    let data = GzDecoder::new(std::io::BufReader::new(File::open(
        source(site).join(name),
    )?));
    Ok(serde_json::from_reader(std::io::BufReader::new(data))?)
}

pub fn footprints(site: &Site) -> Result<Footprints> {
    let mut seen = BTreeMap::new();
    let mut index = BTreeMap::new();
    if purdue(site) {
        let rows: Purdue = read_gzip(site, "openstreetmap-buildings.json.gz")?;
        for (id, usage, _, _, _, rings) in rows.buildings {
            // The pack can split a single OSM feature into multiple polygons.
            // Count occurrences *before* filtering by region.
            let count = seen.entry(id.clone()).or_insert(0);
            let key = if *count == 0 {
                id
            } else {
                format!("{id}:{count}")
            };
            *count += 1;
            if let Some(poly) = polygon(rings, site, None)? {
                insert(&mut index, site, key, poly, Some(usage))?;
            }
        }
    } else {
        ensure!(site.name == HOLDOUT.name, "unsupported site");
        let utm = indy_projection()?;
        let rows: Vec<Row> = read_gzip(site, "buildings.json.gz")?;
        for row in rows {
            if let Some(poly) = polygon(row.geometry.rings, site, Some(&utm))? {
                insert(&mut index, site, row.attributes.id.to_string(), poly, None)?;
            }
        }
    }
    ensure!(!index.is_empty(), "no footprints in {}", site.name);
    let (ids, (shapes, uses)) = index.into_iter().unzip();
    Ok(Footprints { ids, shapes, uses })
}

#[cfg(test)]
mod tests {
    use super::*;
    use geo::Area;

    #[test]
    fn boundary_clipping_retains_both_sides_of_a_courtyard() -> Result<()> {
        let site = Site {
            bounds: [0., 0., 20., 20.],
            ..TRAIN
        };
        let ring = |a, b| Rect::new(a, b).to_polygon().into_inner().0;
        let shape = Polygon::new(
            ring([-2., -1.], [22., 21.]),
            vec![ring([5., -0.5], [12., 20.5])],
        );
        let mut index = BTreeMap::new();
        insert(
            &mut index,
            &site,
            "school".into(),
            shape,
            Some("school".into()),
        )?;
        assert_eq!(index.len(), 2);
        assert!(index.keys().all(|k| k.starts_with("school:edge:")));
        assert!(
            index
                .values()
                .all(|(_, usage)| usage.as_deref() == Some("school"))
        );
        let area = index.values().map(|(p, _)| p.unsigned_area()).sum::<f64>();
        assert!((area - 260.).abs() < 1e-5);
        Ok(())
    }
}
