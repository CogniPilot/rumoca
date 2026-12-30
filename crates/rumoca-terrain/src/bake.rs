//! One authoritative object per footprint, independent of the selected draw LOD.
pub(crate) mod garage;
pub(crate) mod labels;
pub(crate) mod landmarks;
mod tiers;
use crate::{
    Site, Survey, canopy, fit,
    geometry::{self, Building},
    ground,
    mesh::Mesh,
    recipe::{self, Input},
    roads, sites,
    store::Store,
};
use anyhow::{Context, Result};
use flate2::{Compression, write::GzEncoder};
use geo::{
    Area, BoundingRect, Centroid, Closest, ClosestPoint, Intersects, LineString, MultiLineString,
    Rect,
};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::io::Write;

#[derive(Default)]
pub struct Snapshots {
    pub roads: Option<std::path::PathBuf>,
    pub labels: Option<std::path::PathBuf>,
}

impl Site {
    fn uv(&self, x: f64, y: f64) -> [f64; 2] {
        let [w, s, e, n] = self.bounds;
        [(x - w) / (e - w), (n - y) / (n - s)]
    }

    pub(crate) fn local(&self, x: f64, y: f64) -> [f32; 2] {
        let [w, s, e, n] = self.bounds;
        let scale = self.scale();
        [
            ((x - (w + e) / 2.) * scale) as f32,
            ((y - (s + n) / 2.) * scale) as f32,
        ]
    }

    pub(crate) fn ring(&self, line: &LineString) -> Vec<[f32; 2]> {
        line.0
            .iter()
            .take(line.0.len() - 1)
            .map(|c| self.local(c.x, c.y))
            .collect()
    }
}

struct Feature {
    uv: [f64; 2],
    body: Building,
    input: Input,
    upper: Vec<Building>,
    record: Value,
    link: Option<crate::crossing::Link>,
}

fn owner(uv: [f64; 2], level: usize) -> [usize; 2] {
    crate::rules::landmark_owner::evaluate([uv[0], uv[1], (1usize << level) as f64])
        .map(|i| i as usize)
}

// Exclude freeways, ramps, alleys and above-grade decks from likely frontages.
fn frontage_streets(network: &Value) -> Result<MultiLineString> {
    let mut lines = Vec::new();
    for road in network["roads"]
        .as_array()
        .context("Missing street network")?
    {
        if !matches!(
            road["class"].as_str(),
            Some("B" | "C" | "D" | "S1200" | "S1400")
        ) || !road["deck"].is_null()
            || road["level"].as_i64().unwrap_or(0) != 0
        {
            continue;
        }
        let paths: Vec<Vec<[f64; 2]>> = serde_json::from_value(road["paths"].clone())?;
        lines.extend(paths.into_iter().map(LineString::from));
    }
    Ok(MultiLineString(lines))
}

fn coverage(site: &Site, p: &geo::Polygon) -> Vec<[usize; 2]> {
    let Some(b) = p.bounding_rect() else {
        return vec![];
    };
    let [w, s, e, n] = site.bounds;
    let cell = |x: usize, y: usize| [w + (e - w) * x as f64 / 8., n - (n - s) * y as f64 / 8.];
    let [x0, y0] = owner(site.uv(b.min().x, b.max().y), 3);
    let [x1, y1] = owner(site.uv(b.max().x, b.min().y), 3);
    let mut cells = Vec::new();
    for x in x0..=x1 {
        for y in y0..=y1 {
            if p.intersects(&Rect::new(cell(x, y), cell(x + 1, y + 1))) {
                cells.push([x, y]);
            }
        }
    }
    cells
}

fn courthouse(survey: &Survey, usage: Option<&str>, body: &mut Building) -> bool {
    if !matches!(usage, Some("civic" | "courthouse" | "government")) {
        return false;
    }
    let (_, returns) = tiers::samples(
        &survey.site,
        &survey.grid,
        &body.polygon(),
        body.base.into(),
        0.0..f64::MAX,
    );
    geometry::courthouse::fit(body, usage, &returns)
}

fn building(
    survey: &Survey,
    index: usize,
    model: &fit::Model,
    optical: bool,
    streets: &MultiLineString,
    labels: &labels::Labels,
) -> Result<Feature> {
    let site = survey.site;
    let id = &survey.footprints.ids[index];
    let usage = survey.footprints.uses[index].as_deref();
    let poly = &survey.footprints.shapes[index];
    let obs = survey.data[index].as_ref().context("Missing observation")?;
    let (profile, source) = if let Some(heights) = obs.reference {
        (heights, "lidar-quantiles")
    } else if optical {
        (model.heights(obs.input, true)?, "optical-estimate")
    } else {
        (model.heights(obs.input, false)?, "footprint-estimate")
    };
    let center = poly.centroid().context("Empty footprint")?;
    let uv = site.uv(center.x(), center.y());
    let base = ground::elevation(&survey.grid, uv[0], uv[1])?;
    let seed = Sha256::digest(format!("{}/{id}", site.name));
    let street = match streets.closest_point(&center) {
        Closest::SinglePoint(p) => Some(site.local(p.x(), p.y())),
        _ => None,
    };
    // Nearby frontages inherit a common palette and mix of architectural eras.
    let [x, y] = street
        .unwrap_or_else(|| site.local(center.x(), center.y()))
        .map(|v| (v / 140.).floor() as i32);
    let district = Sha256::digest(format!("{}/{x}/{y}", site.name));
    let input = Input {
        program: labels.program(index),
        proxy: None,
        court: None,
        garage: None,
        mapped: None,
        outline: site.ring(poly.exterior()),
        street,
        holes: poly.interiors().iter().map(|r| site.ring(r)).collect(),
        base,
        roof: obs.roof,
        features: obs.input,
        area: poly.unsigned_area() * site.scale().powi(2),
        district: [district[0], district[1]],
        seed: u64::from_le_bytes(seed[0..8].try_into()?),
    };
    let body = input.building(site.name, profile);
    let record = json!({"id":id,"building":usage,"outline":body.outline,"holes":body.holes,"base":base,
        "height":body.height,"rise":body.rise,"source":source,"cell":owner(uv,3),"coverage":coverage(&site,poly)});
    let mut feature = Feature {
        body,
        input,
        upper: vec![],
        uv,
        record,
        link: None,
    };
    let Feature {
        body,
        record,
        input,
        ..
    } = &mut feature;
    if !labels.records[index].is_empty() {
        record["labels"] = json!(labels.records[index]);
        record["street"] = json!(street);
    }
    if usage == Some("parking")
        && !id.contains(":edge:")
        && let Some(frame) = garage::measure(survey, index, &body.polygon())
    {
        record["garage"] = json!(frame);
        eprintln!("{}: parking deck {id} {}", site.name, record["garage"]);
    } else if courthouse(survey, usage, body) {
        input.court = Some([body.height, body.rise]);
        record["source"] = json!("lidar-courthouse");
        record["height"] = json!(body.height);
        record["rise"] = json!(body.rise);
    } else {
        massing(&mut feature, survey, streets);
    }
    Ok(feature)
}

fn massing(feature: &mut Feature, survey: &Survey, streets: &MultiLineString) {
    let site = survey.site;
    let Feature {
        body,
        record,
        upper,
        link,
        ..
    } = feature;
    let base = body.base;
    *link = crate::crossing::find(body, streets, |x, y| site.local(x, y));
    if let Some(bridge) = link {
        record["skybridge"] = bridge.record();
        eprintln!("{}: inferred skybridge at {}", site.name, record["id"]);
        for section in &mut bridge.solids {
            upper.extend(tiers::extract(&site, &survey.grid, section));
        }
    } else {
        *upper = tiers::extract(&site, &survey.grid, body);
    }
    if !upper.is_empty() {
        let mut levels: Vec<_> = upper
            .iter()
            .map(|part| part.base + part.height - base)
            .collect();
        if let Some(bridge) = link {
            levels.extend(bridge.solids.iter().map(|b| b.height));
        } else {
            levels.push(body.height);
        }
        levels.sort_by(f32::total_cmp);
        levels.dedup();
        record["height"] = json!(levels.last());
        record["rise"] = json!(0.);
        record["source"] = json!("lidar-tiers");
        record["roofLevels"] = json!(levels);
    }
}

fn mesh(features: &[&Feature], level: usize) -> Result<Vec<u8>> {
    let mut mesh = if level == 3 {
        Mesh::detailed()
    } else {
        Mesh::default()
    };
    for f in features {
        if let Some(link) = &f.link {
            for block in &link.solids {
                geometry::building(&mut mesh, block, level == 3);
            }
            link.draw(&mut mesh, level == 3);
        } else {
            geometry::building(&mut mesh, &f.body, level == 3);
        }
        for section in &f.upper {
            geometry::building(&mut mesh, section, level == 3);
        }
    }
    let mut zip = GzEncoder::new(Vec::new(), Compression::fast());
    zip.write_all(&mesh.glb())?;
    Ok(zip.finish()?)
}

fn tiles(
    store: &Store,
    survey: &Survey,
    features: &[Feature],
    weights: &str,
) -> Result<Vec<Value>> {
    let mut tiles = Vec::new();
    for level in 0..=3 {
        let count = 1usize << level;
        for cell in 0..count * count {
            let (x, y) = (cell % count, cell / count);
            let (ground, photo) = ground::tile(&survey.photo, &survey.grid, level, x, y)?;
            let mut tile = json!({"level":level,"x":x,"y":y,
                    "ground":store.put("bin",&ground)?,"texture":store.put("jpg",&photo)?,
                    "buildings":null});
            if level >= 2 {
                let group: Vec<_> = features
                    .iter()
                    // Each garage has its own continuous decks and collision surfaces.
                    .filter(|f| owner(f.uv, level) == [x, y] && f.record.get("garage").is_none())
                    .collect();
                tile["buildings"] = json!(store.put("glb.gz", &mesh(&group, level)?)?);
                let inputs = group.iter().map(|f| &f.input).collect();
                tile["recipe"] = json!(recipe::write(
                    store,
                    weights,
                    survey.site.name,
                    [level, x, y],
                    inputs
                )?);
            }
            tiles.push(tile);
        }
    }
    Ok(tiles)
}

fn trees(survey: &Survey, roads: &Value) -> Result<Vec<[f32; 5]>> {
    let site = survey.site;
    let mut crowns = canopy::trees(
        &site,
        &survey.photo,
        &survey.grid,
        &survey.footprints.shapes,
    );
    let before = crowns.len();
    roads::exclude_streets(&site, roads, &mut crowns)?;
    eprintln!(
        "{}: excluded {} possible trunks in road corridors",
        site.name,
        before - crowns.len()
    );
    crowns
        .into_iter()
        .map(|[x, y, r, h]| {
            let [u, v] = site.uv(x, y);
            let [east, north] = site.local(x, y);
            Ok([
                east,
                north,
                ground::elevation(&survey.grid, u, v)?,
                r as f32,
                h as f32,
            ])
        })
        .collect()
}

pub fn region(
    store: &Store,
    survey: &Survey,
    model: &fit::Model,
    weights: &str,
    optical: bool,
    cache: &std::path::Path,
    snapshots: Snapshots,
) -> Result<Value> {
    let site = survey.site;
    let roads = roads::network(&site, cache, snapshots.roads.as_deref())?;
    let labels = labels::Labels::read(&site, &survey.footprints, snapshots.labels.as_deref())?;
    let streets = frontage_streets(&roads)?;
    let mut features = survey
        .data
        .iter()
        .enumerate()
        .filter(|(_, obs)| obs.is_some())
        .map(|(i, _)| building(survey, i, model, optical, &streets, &labels))
        .collect::<Result<Vec<_>>>()?;
    let landmarks = landmarks::publish(store, &site, &labels, &mut features)?;
    let records: Vec<_> = features.iter().map(|f| &f.record).collect();
    let trees = trees(survey, &roads)?;
    let tiles = tiles(store, survey, &features, weights)?;
    let provenance = if sites::purdue(&site) {
        "OpenStreetMap contributors (ODbL 1.0) https://www.openstreetmap.org/copyright"
    } else {
        "City of Indianapolis and Marion County, IndyGIS"
    };
    eprintln!(
        "{}: {} tiles, {} buildings, {} crowns",
        site.name,
        tiles.len(),
        records.len(),
        trees.len()
    );
    Ok(
        json!({"site":site,"mapSource":provenance,"labelSource":labels.source,"scale":site.scale(),
        "roads":store.json(&roads)?,"trees":store.json(&trees)?,
        "footprints":store.json(&records)?,"tiles":tiles,"landmarks":landmarks}),
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn frontage_skips_closer_alleys_and_bridges() -> Result<()> {
        let streets = frontage_streets(&json!({"roads":[
            {"class":"E","paths":[[[0.,1.],[5.,1.]]]},
            {"class":"B","level":1,"paths":[[[0.,2.],[5.,2.]]]},
            {"class":"S1400","paths":[[[0.,8.],[5.,8.]]]}
        ]}))?;
        assert_eq!(
            streets.closest_point(&geo::Point::new(2., 0.)),
            Closest::SinglePoint(geo::Point::new(2., 8.))
        );
        Ok(())
    }

    #[test]
    fn one_building_can_touch_four_tiles() {
        let site = Site {
            name: "corner",
            year: 2016,
            bounds: [0., 0., 80., 80.],
        };
        let p = Rect::new([38., 37.], [42., 43.]).to_polygon();
        assert_eq!(coverage(&site, &p), [[3, 3], [3, 4], [4, 3], [4, 4]]);
        assert_eq!(owner(site.uv(40., 40.), 3), [4, 4]);
    }
    #[test]
    fn single_owner_at_cell_boundaries() {
        for uv in [[0., 0.], [0.5, 0.375], [1., 1.]] {
            assert_eq!(owner(uv, 3).map(|v| v / 2), owner(uv, 2));
        }
        assert_eq!(owner([0.5, 1.], 3), [4, 7]);
    }
}
