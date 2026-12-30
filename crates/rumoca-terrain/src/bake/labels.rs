//! Associate public uses with an existing footprint, never by proximity alone.
//! Closed OSM ways carry even area ids, multipolygon relations odd area ids.
use crate::{Site, sites::Footprints};
use anyhow::{Context, Result, ensure};
use geo::{Area, Contains, Point};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::{collections::BTreeMap, fs, path::Path};

#[derive(Deserialize)]
struct Map {
    elements: Vec<Element>,
}

#[derive(Deserialize)]
struct Element {
    #[serde(rename = "type")]
    kind: String,
    id: u64,
    lat: Option<f64>,
    lon: Option<f64>,
    #[serde(default)]
    tags: BTreeMap<String, String>,
}

#[derive(Serialize)]
pub(super) struct Label {
    osm: String,
    program: u8,
    name: String,
    position: Option<[f32; 2]>,
}

impl Element {
    fn program(&self) -> u8 {
        program(&self.tags)
    }
}
pub(crate) fn program(tags: &BTreeMap<String, String>) -> u8 {
    let tag = |k: &str| tags.get(k).map(String::as_str).unwrap_or("");
    if tag("access") == "private"
        || matches!(
            tag("building"),
            "house" | "detached" | "residential" | "terrace"
        )
    {
        return 0;
    }
    if matches!(tag("amenity"), "cinema" | "theatre") {
        return 3;
    }
    if tag("building") == "apartments" {
        return 1;
    }
    let shop = !matches!(tag("shop"), "" | "no" | "vacant" | "closed");
    let service = matches!(
        tag("amenity"),
        "cafe" | "restaurant" | "fast_food" | "pub" | "bar" | "bank" | "ice_cream" | "pharmacy"
    );
    let lodging = matches!(tag("tourism"), "hotel" | "motel" | "hostel");
    let office = !matches!(tag("office"), "" | "no" | "vacant");
    if shop
        || service
        || lodging
        || office
        || tag("railway") == "station"
        || matches!(
            tag("building"),
            "retail" | "hotel" | "commercial" | "train_station"
        )
    {
        2
    } else {
        0
    }
}

pub(crate) fn public_name(tags: &BTreeMap<String, String>, program: u8) -> Option<&str> {
    if program < 2 || tags.get("access").is_some_and(|v| v == "private") {
        return None;
    }
    ["name", "brand"]
        .into_iter()
        .filter_map(|key| tags.get(key))
        .map(|s| s.trim())
        .find(|s| !s.is_empty() && s.chars().count() <= 55 && !s.contains(char::is_control))
}

impl Element {
    fn point(&self) -> Option<Point> {
        let r = 6378137.;
        Some(Point::new(
            self.lon?.to_radians() * r,
            self.lat?.to_radians().tan().asinh() * r,
        ))
    }
    fn locate(&self, footprints: &Footprints) -> Option<usize> {
        if let Some(area) = self.area() {
            return footprints
                .ids
                .iter()
                .enumerate()
                .filter(|(_, s)| s.split(':').next() == Some(area.as_str()))
                .max_by(|(a, _), (b, _)| {
                    footprints.shapes[*a]
                        .unsigned_area()
                        .total_cmp(&footprints.shapes[*b].unsigned_area())
                })
                .map(|(i, _)| i);
        }
        let point = self.point()?;
        footprints
            .shapes
            .iter()
            .enumerate()
            .filter(|(_, p)| p.contains(&point))
            .min_by(|(_, a), (_, b)| a.unsigned_area().total_cmp(&b.unsigned_area()))
            .map(|(i, _)| i)
    }

    fn area(&self) -> Option<String> {
        let offset = match self.kind.as_str() {
            "way" => 0,
            "relation" => 1,
            _ => return None,
        };
        Some(format!("a{}", self.id * 2 + offset))
    }
}

pub(super) struct Labels {
    pub records: Vec<Vec<Label>>,
    pub source: Value,
    pub wikidata: BTreeMap<String, String>,
}
impl Labels {
    pub(super) fn program(&self, i: usize) -> u8 {
        self.records[i].first().map_or(0, |r| r.program)
    }
    pub(super) fn read(site: &Site, footprints: &Footprints, file: Option<&Path>) -> Result<Self> {
        let mut records: Vec<Vec<Label>> = footprints.shapes.iter().map(|_| Vec::new()).collect();
        let mut wikidata = BTreeMap::new();
        let Some(path) = file else {
            return Ok(Self {
                records,
                wikidata,
                source: Value::Null,
            });
        };
        let bytes = fs::read(path).with_context(|| path.display().to_string())?;
        let map: Map =
            serde_json::from_slice(&bytes).context("Expected OpenStreetMap JSON map extract")?;
        for object in map.elements {
            if let Some(key) = object.tags.get("wikidata")
                && let Some(area) = object.area()
            {
                wikidata.insert(area, key.clone());
            }
            let program = object.program();
            if program == 0 {
                continue;
            }
            let Some(i) = object.locate(footprints) else {
                continue;
            };
            let private = matches!(
                footprints.uses[i].as_deref(),
                Some("parking" | "house" | "residential" | "detached" | "terrace")
            );
            if private {
                continue;
            }
            let name = public_name(&object.tags, program).unwrap_or("");
            records[i].push(Label {
                osm: format!("{}/{}", object.kind, object.id),
                program,
                name: name.to_owned(),
                position: object.point().map(|p| site.local(p.x(), p.y())),
            });
        }
        for group in &mut records {
            group.sort_by(|a, b| b.program.cmp(&a.program).then(a.osm.cmp(&b.osm)));
        }
        let matched = records.iter().filter(|r| !r.is_empty()).count();
        ensure!(
            matched > 0 || footprints.ids.iter().any(|id| wikidata.contains_key(id)),
            "No eligible labels matched {}. Check snapshot bounds",
            site.name
        );
        eprintln!("{}: mapped uses on {matched} buildings", site.name);
        Ok(Self {
            records,
            wikidata,
            source: json!({"provider":"© OpenStreetMap contributors",
            "license":"ODbL 1.0","url":"https://www.openstreetmap.org/copyright",
            "sha256":format!("{:x}",Sha256::digest(bytes)),"matched":matched}),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use geo::Rect;
    #[test]
    fn public_names_match_by_area_and_containment_without_private_labels() -> Result<()> {
        let map = json!({"elements":[
            {"type":"node","id":4,"lat":0.,"lon":0.,"tags":{"name":"Cinema","amenity":"cinema"}},
            {"type":"node","id":5,"lat":0.,"lon":1.,"tags":{"name":"Outside","amenity":"cafe"}},
            {"type":"node","id":6,"lat":0.,"lon":0.,"tags":{"name":"Private","shop":"books","access":"private"}},
            {"type":"way","id":1,"tags":{"name":"Apartment name","building":"apartments","wikidata":"Q99"}},
            {"type":"relation","id":1,"tags":{"name":"Books","shop":"books"}}
        ]});
        let shapes = [2., 4.].map(|r| Rect::new([-r, -r], [r, r]).to_polygon());
        let footprints = Footprints {
            shapes: shapes.into(),
            ids: vec!["a2".into(), "a3".into()],
            uses: vec![None, None],
        };
        let file = tempfile::NamedTempFile::new()?;
        fs::write(file.path(), serde_json::to_vec(&map)?)?;
        let labels = Labels::read(&crate::sites::TAPAWINGO, &footprints, Some(file.path()))?;
        assert_eq!(labels.program(0), 3);
        assert_eq!(labels.wikidata["a2"], "Q99");
        assert_eq!(labels.records[0].len(), 2);
        assert!(labels.records[0][1].name.is_empty());
        assert_eq!(labels.records[1][0].name, "Books");
        Ok(())
    }
}
