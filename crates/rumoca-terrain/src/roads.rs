//! Site-wide driving geometry independent of terrain and visual tile selection.
//! Preserve the city street level even when two paths cross in plan.

use std::{collections::BTreeMap, fs::File, path::Path};

use anyhow::{Context, Result, ensure};
use geo::{Distance, Euclidean, Intersects, Line, Rect};
use proj::Proj;
use serde::Deserialize;
use serde_json::{Value, json};

use crate::{Site, sites};

// Indianapolis/Resources/README.md defines the deck datum in EPSG:26916.
const ORIGIN: [f64; 3] = [572265., 4402241., 215.];
type Point = [f64; 2];

#[derive(Deserialize)]
struct Road {
    attributes: Attributes,
    geometry: Geometry,
}

impl Road {
    fn project_paths(&self, utm: &Proj) -> Result<Vec<Vec<Point>>> {
        self.geometry
            .paths
            .iter()
            .map(|path| path.iter().map(|&p| project(utm, p)).collect())
            .collect()
    }
}

#[derive(Deserialize)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
struct Attributes {
    objectid: u64,
    full_stname: Option<String>,
    strclass: String,
    strlevel: i32,
    strsubtype: i32,
    oper_status: String,
}

#[derive(Deserialize)]
struct Geometry {
    paths: Vec<Vec<Point>>,
}

#[derive(Deserialize)]
struct Corridors {
    decks: Vec<Deck>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Deck {
    id: String,
    name: String,
    source_centerline_ids: Vec<u64>,
    half_width: f64,
    lanes: u8,
    profile: Vec<(f64, Option<f64>)>,
    centerline: Option<Vec<Point>>,
    grade_axis: Option<String>,
    #[serde(default)]
    reverse: bool,
    #[serde(default)]
    fill_ranges: Vec<Point>,
}

fn project(utm: &Proj, [e, n]: Point) -> Result<Point> {
    let (x, y) = utm.convert((e, n))?;
    Ok([x, y].map(|v| (v * 100.).round() / 100.))
}

impl Deck {
    // Keep the authored alignment override on Bates. Each southbound path
    // needs reversing to follow increasing profile station, not traffic flow.
    fn alignment(&self, roads: &BTreeMap<u64, Road>) -> Result<Vec<Point>> {
        if let Some(line) = &self.centerline {
            return Ok(line
                .iter()
                .map(|[x, y]| [x + ORIGIN[0], y + ORIGIN[1]])
                .collect());
        }
        let mut line = vec![];
        for id in &self.source_centerline_ids {
            let road = roads.get(id).context("Unknown deck centerline")?;
            let [path] = road.geometry.paths.as_slice() else {
                anyhow::bail!("Expected one centerline for IndyGIS {id}");
            };
            let mut path = path.clone();
            if self.reverse {
                path.reverse();
            }
            ensure!(
                line.is_empty() || line.last() == path.first(),
                "Gap at IndyGIS {id}"
            );
            line.extend(path);
        }
        line.dedup();
        Ok(line)
    }

    fn export(&self, roads: &BTreeMap<u64, Road>, utm: &Proj) -> Result<Value> {
        let points = self.alignment(roads)?;
        let mut length = 0.;
        let mut distance = vec![0.];
        for [[x, y], [u, v]] in points.array_windows() {
            length += (x - u).hypot(y - v);
            distance.push(length);
        }
        ensure!(length > 0., "Empty deck {}", self.id);
        let axis = self.grade_axis.as_deref().unwrap_or("fraction");
        let mut line = vec![];
        for (pt, d) in points.iter().zip(distance) {
            let [x, y] = project(utm, *pt)?;
            let station = match axis {
                "north" => ((pt[1] - ORIGIN[1]) * 100.).round() / 100.,
                "fraction" => d / length,
                _ => anyhow::bail!("Unknown deck profile axis {axis}"),
            };
            line.push([x, y, station]);
        }
        let profile: Vec<_> = self
            .profile
            .iter()
            .map(|(s, z)| (s, z.map(|v| v + ORIGIN[2])))
            .collect();
        let direction = self
            .name
            .split_whitespace()
            .last()
            .filter(|s| matches!(*s, "northbound" | "southbound"));
        Ok(json!({
            "id":self.id, "name":self.name, "sourceCenterlineIds":self.source_centerline_ids,
            "halfWidth":self.half_width, "lanes":self.lanes, "direction":direction,
            "centerline":line, "gradeAxis":axis, "profile":profile, "fillRanges":self.fill_ranges,
        }))
    }
}

// Indianapolis' street bake defines the A–F half widths in metres.
fn street_half_width(class: &str) -> f64 {
    match class {
        "A" => 6.7,
        "B" => 7.1,
        "C" => 5.6,
        "D" => 4.3,
        "E" => 2.4,
        _ => 2.,
    }
}

pub fn network(site: &Site, cache: &Path, snapshot: Option<&Path>) -> Result<Value> {
    let mut layer = json!({
        "version":1, "site":site.name, "bounds":site.bounds, "crs":"EPSG:3857",
        "roads":[], "decks":[],
    });
    if sites::purdue(site) {
        layer["coverage"] = json!("clipped");
        let (source, roads) = osm::read(site, cache, snapshot)?;
        layer["source"] = source;
        layer["roads"] = Value::Array(roads);
        return Ok(layer);
    }
    ensure!(site.name == sites::HOLDOUT.name, "Unsupported road survey");
    let [w, s, e, n] = site.bounds;
    let bounds = Rect::new([w, s], [e, n]);
    let utm = sites::indy_projection()?;
    let rows: Vec<Road> = sites::read_gzip(site, "roads.json.gz")?;
    let mut roads = BTreeMap::new();
    let mut projected = BTreeMap::new();
    let mut selected = BTreeMap::new();
    for road in rows {
        let a = &road.attributes;
        if a.oper_status != "BUILT" {
            continue;
        }
        let paths = road.project_paths(&utm)?;
        let intersects = paths.iter().any(|path| {
            path.array_windows()
                .any(|&[a, b]| bounds.intersects(&Line::new(a, b)))
        });
        if intersects {
            selected.insert(a.objectid, None);
        }
        projected.insert(a.objectid, paths);
        ensure!(
            roads.insert(a.objectid, road).is_none(),
            "Duplicate IndyGIS road ID"
        );
    }
    // Retain whole approaches where an included centerline starts a deck.
    let input: Corridors =
        serde_json::from_reader(File::open(sites::source(site).join("road-deck.json"))?)?;
    let mut decks = vec![];
    for deck in &input.decks {
        if deck
            .source_centerline_ids
            .iter()
            .any(|id| selected.contains_key(id))
        {
            decks.push(deck.export(&roads, &utm)?);
            for &id in &deck.source_centerline_ids {
                selected.insert(id, Some(&deck.id));
            }
        }
    }
    let mut segments = vec![];
    for (id, deck) in selected {
        let road = roads.get(&id).context("Unknown road segment")?;
        let a = &road.attributes;
        segments.push(json!({
            "id":id, "name":a.full_stname, "class":a.strclass, "subtype":a.strsubtype,
            "level":a.strlevel, "paths":projected[&id], "deck":deck,
            "halfWidth":street_half_width(&a.strclass),
        }));
    }
    layer["coverage"] = json!("built");
    layer["source"] =
        json!("IndyGIS street centerlines (OPER_STATUS=BUILT), Indianapolis road-deck.json");
    layer["deckProfile"] = json!({
        "centerline":["x","y","station"], "profile":["station","estimatedElevationMeters"],
        "nullElevation":"ground", "northOrigin":ORIGIN[1], "northCrs":"EPSG:26916",
    });
    layer["roads"] = Value::Array(segments);
    layer["decks"] = Value::Array(decks);
    Ok(layer)
}

/// Exclude trunks on the travelled surface, allowing crowns to overhang.
pub fn exclude_streets(site: &Site, roads: &Value, trees: &mut Vec<[f64; 4]>) -> Result<()> {
    let mut segments = Vec::new();
    let mut add = |path: &[Point], half: f64| {
        // Account for a trunk radius independently of the detected crown radius.
        let clearance = (half + 0.25) / site.scale();
        for &[a, b] in path.array_windows() {
            segments.push((Line::new(a, b), clearance));
        }
    };
    for road in roads["roads"]
        .as_array()
        .context("Missing street network")?
    {
        if !road["deck"].is_null() {
            continue;
        }
        let paths: Vec<Vec<Point>> = serde_json::from_value(road["paths"].clone())?;
        let width = road["halfWidth"].as_f64().context("Missing street width")?;
        for path in paths {
            add(&path, width);
        }
    }
    for deck in roads["decks"].as_array().context("Missing decks")? {
        let line: Vec<[f64; 3]> = serde_json::from_value(deck["centerline"].clone())?;
        let path: Vec<_> = line.into_iter().map(|[x, y, _]| [x, y]).collect();
        add(
            &path,
            deck["halfWidth"].as_f64().context("Missing deck width")?,
        );
    }
    trees.retain(|&[x, y, _, _]| {
        let trunk = geo::Point::new(x, y);
        !segments
            .iter()
            .any(|(line, r)| Euclidean.distance(&trunk, line) <= *r)
    });
    Ok(())
}

mod osm;

#[cfg(test)]
mod tests {
    use super::*;
    use geo::LineString;

    #[test]
    fn bates_street_crosses_i65_on_a_separate_surface() -> Result<()> {
        // A small window around the existing two-level Modelica crossing.
        let site = Site {
            bounds: [-9589399., 4831555., -9589388., 4831566.],
            ..sites::HOLDOUT
        };
        let layer = network(&site, Path::new("."), None)?;
        let decks = layer["decks"].as_array().unwrap();
        assert_eq!(decks.len(), 1);
        let bates = &decks[0];
        assert_eq!(bates["id"], "bates");
        assert_eq!(bates["profile"][1], json!([0.47, 226.5]));
        assert!(bates["profile"][0][1].is_null());
        assert!(bates["direction"].is_null());
        let roads = layer["roads"].as_array().unwrap();
        let road = |id: u64| roads.iter().find(|r| r["id"] == id).unwrap();
        let (over, under) = (road(199625), road(188109));
        assert_eq!(over["deck"], bates["id"]);
        assert_eq!(over["level"], 1);
        assert_eq!(under["name"], "I-65");
        assert!(under["deck"].is_null());
        assert_eq!(under["level"], 0);
        let path = |road: &Value| {
            LineString::from(
                serde_json::from_value::<Vec<Point>>(road["paths"][0].clone()).unwrap(),
            )
        };
        assert!(path(over).intersects(&path(under)));
        let [x, y]: Point = serde_json::from_value(under["paths"][0][0].clone())?;
        assert!((x + 9589395.24).hypot(y - 4831517.22) < 1.);
        Ok(())
    }

    #[test]
    fn full_decks_reference_complete_roads_and_keep_traffic_separate_from_station_order()
    -> Result<()> {
        let layer = network(&sites::HOLDOUT, Path::new("."), None)?;
        let roads = layer["roads"].as_array().unwrap();
        let decks = layer["decks"].as_array().unwrap();
        assert_eq!(decks.len(), 5);
        assert!(
            roads
                .array_windows()
                .all(|[a, b]| a["id"].as_u64() < b["id"].as_u64())
        );
        for deck in decks {
            let ids = deck["sourceCenterlineIds"].as_array().unwrap();
            for id in ids {
                assert!(
                    roads
                        .iter()
                        .any(|r| r["id"] == *id && r["deck"] == deck["id"])
                );
            }
            let line = deck["centerline"].as_array().unwrap();
            assert!(
                line.array_windows()
                    .all(|[a, b]| a[2].as_f64() < b[2].as_f64())
            );
        }
        let south = decks
            .iter()
            .find(|d| d["id"] == "interstate-south")
            .unwrap();
        assert_eq!(south["direction"], "southbound");
        assert_eq!(south["centerline"][0][2], -101.);
        Ok(())
    }

    #[test]
    fn trunks_use_metres_and_the_authored_deck_alignment() -> Result<()> {
        let site = sites::TRAIN;
        let unit = 1. / site.scale();
        let layer = json!({
            "roads":[{"halfWidth":4.3,"paths":[[[0,0],[100,0]]]},
                {"halfWidth":12,"paths":[[[0,10],[100,10]]],"deck":"bates"}],
            "decks":[{"halfWidth":2,"centerline":[[0,20,0],[100,20,1]]}]
        });
        let overhang = [50., 5. * unit, 6., 10.];
        let mut trees = vec![
            [50., 4. * unit, 1., 4.],
            overhang,
            [50., 20. - 2. * unit, 2., 5.],
        ];
        exclude_streets(&site, &layer, &mut trees)?;
        assert_eq!(trees, [overhang]);
        Ok(())
    }
}
