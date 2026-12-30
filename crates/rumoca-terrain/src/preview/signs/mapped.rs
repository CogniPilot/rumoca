//! Join public names to only the owned, rendered parcel with the same source id.
use super::{Frontage, Label, render};
use crate::{
    bake::labels::{program, public_name},
    geodata::{Chart, Map, Point},
    inference::Model,
    parcel::Input,
};
use anyhow::Result;
use std::collections::BTreeMap;

type Tags = BTreeMap<String, String>;

pub(in crate::preview) struct Mapped(BTreeMap<u64, Vec<Label>>);

fn position(tags: &Tags, chart: Chart) -> Option<[f32; 2]> {
    let lat = tags.get("poi:lat")?.parse::<f64>().ok()?;
    let lon = tags.get("poi:lon")?.parse::<f64>().ok()?;
    if !(lat.abs() < 86. && lon.abs() <= 180.) {
        return None;
    }
    Some(chart.local(&Point { lat, lon }).map(|v| v as f32))
}

fn tenants(tags: &Tags, chart: Chart) -> Vec<Label> {
    if tags.get("access").is_some_and(|a| a == "private")
        || matches!(
            tags.get("building").map(String::as_str),
            Some("house" | "detached" | "residential" | "terrace" | "apartments" | "parking")
        )
    {
        return vec![];
    }
    let named = tags
        .get("tenants")
        .and_then(|data| serde_json::from_str::<Vec<Tags>>(data).ok())
        .unwrap_or_default();
    let entries = if named.is_empty() {
        std::slice::from_ref(tags)
    } else {
        &named
    };
    entries
        .iter()
        .filter_map(|row| {
            let program = program(row);
            let name = public_name(row, program)?.to_owned();
            Some(Label {
                name,
                program,
                position: position(row, chart),
            })
        })
        .collect()
}

impl Mapped {
    pub(in crate::preview) fn read(map: &Map, chart: Chart, seed: fn(u64) -> u64) -> Self {
        let mut labels = BTreeMap::new();
        for way in &map.elements {
            if !way.tags.contains_key("building") {
                continue;
            }
            let names = tenants(&way.tags, chart);
            if !names.is_empty() {
                labels.insert(seed(way.id), names);
            }
        }
        Self(labels)
    }

    pub(in crate::preview) fn build(
        mut self,
        inputs: &[Input],
        model: &Model,
        solids: &mut Vec<[f32; 7]>,
    ) -> Result<Vec<u8>> {
        let mut boards = vec![];
        for input in inputs {
            if input.garage.is_some() || input.court.is_some() {
                continue;
            }
            let Some(labels) = self.0.remove(&input.seed) else {
                continue;
            };
            let mut outline = input.outline.clone();
            if input.program < 4 && input.holes.is_empty() {
                crate::geometry::house_outline(&mut outline);
            }
            let front = Frontage {
                outline,
                base: input.base,
                height: input.profile(model)?[0] as f32,
                street: input.street,
                labels,
            };
            boards.extend(front.signs());
        }
        if boards.is_empty() {
            return Ok(vec![]);
        }
        // Deterministic parcel order also bounds the atlas in very dense cells.
        boards.truncate((8192 / super::H * super::COLS) as usize);
        render(&boards, true, |parts| solids.extend_from_slice(parts))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn stations_keep_their_mapped_name() -> Result<()> {
        let tags = serde_json::from_value(json!({
            "building":"yes","railway":"station","name":"Central"
        }))?;
        let labels = tenants(&tags, Chart::new(0., 0.));
        assert_eq!(labels.len(), 1);
        assert_eq!(labels[0].name, "Central");
        Ok(())
    }

    #[test]
    fn two_tenants_use_their_own_wall_and_only_public_names() -> Result<()> {
        let tags = serde_json::from_value(json!({
            "building":"retail", "name":"Whole mall", "tenants":json!([
                {"shop":"books","name":"East Books","poi:lat":"0","poi:lon":"0.00008"},
                {"amenity":"cinema","brand":"West Cinema","poi:lat":"0","poi:lon":"-0.00008"},
                {"shop":"books","access":"private","name":"Do not display"},
                {"shop":"books","name":"Unusable\nname"}
            ]).to_string()
        }))?;
        let chart = Chart::new(0., 0.);
        let labels = tenants(&tags, chart);
        assert_eq!(labels.len(), 2);
        let front = Frontage {
            outline: vec![[-10., -10.], [10., -10.], [10., 10.], [-10., 10.]],
            base: 12.,
            height: 7.,
            street: None,
            labels,
        };
        let boards = front.signs();
        assert_eq!(boards.len(), 2);
        assert_eq!((&*boards[0].title, boards[0].origin.x), ("East Books", 10.));
        assert_eq!(
            (&*boards[1].title, boards[1].origin.x),
            ("WEST CINEMA", -10.)
        );
        let mut solids = Vec::new();
        let bytes = render(&boards, true, |parts| solids.extend_from_slice(parts))?;
        let (doc, buffer) = crate::preview::glb::decode(&bytes)?;
        assert_eq!(doc["materials"][0]["name"], "Shop signs");
        assert_eq!(doc["images"].as_array().unwrap().len(), 1);
        let view = &doc["bufferViews"][doc["images"][0]["bufferView"].as_u64().unwrap() as usize];
        let start = view["byteOffset"].as_u64().unwrap() as usize;
        let end = start + view["byteLength"].as_u64().unwrap() as usize;
        let atlas = image::load_from_memory(&buffer[start..end])?.into_rgb8();
        assert_eq!(atlas.dimensions(), (1024, 48));
        assert_eq!(atlas[(0, 0)].0, [17, 36, 48]);
        assert_eq!(atlas[(256, 0)].0, [116, 14, 18]);
        assert!(atlas.pixels().any(|p| p.0 == [255, 245, 215]));
        assert!(!solids.is_empty());
        Ok(())
    }
}
