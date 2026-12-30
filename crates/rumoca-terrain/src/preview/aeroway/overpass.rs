//! Translate an Overpass out geom snapshot to the same projected plan as a survey.
use super::{Axis, End, Feature, Geometry, Plan, bay};
use crate::preview::glb;
use anyhow::{Context, Result, ensure};
use serde::Serialize;

/// One usable runway threshold in local EN metres, with true heading in degrees.
#[derive(Debug, Serialize, PartialEq)]
pub struct Departure {
    pub runway: String,
    pub east: f64,
    pub north: f64,
    pub heading: f64,
    pub length: f64,
    pub width: f64,
}

impl Departure {
    fn new(axis: Axis, end: Option<End>) -> Self {
        let runway = end.map_or_else(String::new, |end| {
            let suffix = match end.suffix {
                Some(10) => "L",
                Some(11) => "C",
                Some(12) => "R",
                _ => "",
            };
            format!("{:02}{suffix}", end.number)
        });
        Self {
            runway,
            east: axis.origin.x,
            north: axis.origin.y,
            heading: axis
                .along
                .x
                .atan2(axis.along.y)
                .to_degrees()
                .rem_euclid(360.),
            length: axis.span,
            width: axis.width,
        }
    }
}

fn geometry(way: &bay::Way, role: &str) -> Option<Geometry> {
    if way.kind == "node" && role == "holding_position" {
        return Some(Geometry::Point([way.lon?, way.lat?]));
    }
    if way.kind != "way" || way.geometry.len() < 2 {
        return None;
    }
    let points = way
        .geometry
        .iter()
        .map(|p| [p.lon, p.lat])
        .collect::<Vec<_>>();
    if role == "holding_position" {
        // Many crossings are mapped both as a stop bar and its centre node.
        let [a, b] = [points[(points.len() - 1) / 2], points[points.len() / 2]];
        return Some(Geometry::Point([(a[0] + b[0]) / 2., (a[1] + b[1]) / 2.]));
    }
    let closed = points.len() >= 4 && points.first() == points.last();
    if closed && (role != "taxiway" || way.tags.get("area").is_some_and(|s| s == "yes")) {
        Some(Geometry::Polygon(vec![points]))
    } else if role != "apron" {
        Some(Geometry::LineString(points))
    } else {
        None
    }
}

fn plan(bytes: &[u8], lat: f64, lon: f64, runways_only: bool) -> Result<Plan> {
    ensure!(
        lat.abs() < 90. && lon.abs() <= 180.,
        "Invalid airport origin"
    );
    let mut map: bay::Map = serde_json::from_slice(bytes)?;
    map.elements.sort_by_key(|way| way.id);
    let mut plan = Plan {
        chart: Some(bay::Chart::new(lat, lon)),
        ..Plan::default()
    };
    for way in map.elements {
        let Some(role) = way.tags.get("aeroway").map(String::as_str) else {
            continue;
        };
        if role != "runway"
            && (runways_only || !matches!(role, "taxiway" | "apron" | "holding_position"))
        {
            continue;
        }
        if let Some(shape) = geometry(&way, role) {
            plan.add(Feature {
                properties: serde_json::to_value(way.tags)?,
                geometry: shape,
            })?;
        }
    }
    plan.stops
        .sort_by(|a, b| a.x.total_cmp(&b.x).then_with(|| a.y.total_cmp(&b.y)));
    plan.stops.dedup();
    ensure!(
        !plan.runways.is_empty(),
        "No paved runway with usable geometry in airport map"
    );
    Ok(plan)
}

fn thresholds(plan: &mut Plan) -> Vec<Departure> {
    plan.runways.sort_by(super::Runway::order);
    plan.runways
        .iter()
        .flat_map(|r| {
            [
                Departure::new(r.usable, r.ends[0]),
                Departure::new(r.usable.reversed(), r.ends[1]),
            ]
        })
        .collect()
}

/// Get both directions of each usable runway in crossing-priority order.
pub fn departures(bytes: &[u8], latitude: f64, longitude: f64) -> Result<Vec<Departure>> {
    Ok(thresholds(&mut plan(bytes, latitude, longitude, true)?))
}

/// Flat airport in east/up/south metres with its local PBR maps embedded.
pub fn dynamic(bytes: &[u8], latitude: f64, longitude: f64, elevation: f32) -> Result<Vec<u8>> {
    ensure!(elevation.is_finite(), "Invalid airport elevation");
    let mut plan = plan(bytes, latitude, longitude, false)?;
    let starts = thresholds(&mut plan);
    let bytes = plan
        .draw(None, |_| elevation)?
        .context("No paved airport surfaces")?;
    let (mut doc, data) = glb::decode(&bytes)?;
    doc["extras"]["departures"] = serde_json::to_value(starts)?;
    glb::encode(&mut doc, &data)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn named_parallel_runway_faces_the_same_way_as_a_reference() -> Result<()> {
        let mut map = json!({"elements":[{
            "type":"way","id":1,"tags":{"aeroway":"runway","name":"4L/22R"},
            "geometry":[{"lat":30.2100308,"lon":-91.9847471},{"lat":30.2016528,"lon":-91.9924983}]
        }]});
        let bytes = serde_json::to_vec(&map)?;
        let starts = departures(&bytes, 30.205299, -91.987602)?;
        assert_eq!(starts[0].runway, "22R");
        assert_eq!(starts[1].runway, "04L");
        assert!((starts[0].heading - 218.64).abs() < 0.1);
        assert!((starts[1].heading - 38.64).abs() < 0.1);
        assert!(starts[0].north > starts[1].north && starts[0].east > starts[1].east);
        let tags = &mut map["elements"][0]["tags"];
        tags["ref"] = json!("04L/22R");
        tags["name"] = json!("04R/22L");
        let mapped = serde_json::to_vec(&map)?;
        assert_eq!(departures(&mapped, 30.205299, -91.987602)?, starts);
        // Matching departure metadata and paint, including the L/R glyphs.
        let airport = |input: &[u8]| dynamic(input, 30.205299, -91.987602, 13.);
        assert!(airport(&bytes)? == airport(&mapped)?);
        Ok(())
    }

    #[test]
    fn unrelated_names_do_not_assign_threshold_codes() {
        for name in ["Main runway", "4L/West", "05/23/12", "1/2"] {
            assert_eq!(End::mapped(&json!({"name":name})), [None, None]);
        }
    }

    #[test]
    fn displaced_pavement_is_drawn_but_never_used_as_a_separate_start() -> Result<()> {
        let map = json!({"elements":[
            {"type":"way","id":2,"tags":{"aeroway":"runway","ref":"09R/27L","width":"45"},
                "geometry":[{"lat":-24.0,"lon":32.02},{"lat":-24.0,"lon":32.0}]},
            {"type":"way","id":1,"tags":{"aeroway":"runway","ref":"09R/27L","width":"45","runway":"displaced_threshold"},
                "geometry":[{"lat":-24.0,"lon":32.0},{"lat":-24.0,"lon":31.999}]}
        ]});
        let bytes = serde_json::to_vec(&map)?;
        let starts = departures(&bytes, -24., 32.)?;
        assert_eq!(starts.len(), 2);
        assert_eq!(starts[0].runway, "27L");
        assert_eq!(starts[0].heading, 270.);
        assert_eq!(starts[1].runway, "09R");
        assert_eq!(starts[1].heading, 90.);
        assert!(starts[1].east.abs() < 1e-6);
        assert!((starts[0].east - 2033.9).abs() < 1.);
        let (glb, _) = glb::decode(&dynamic(&bytes, -24., 32., 140.)?)?;
        assert_eq!(glb["extras"]["departures"], serde_json::to_value(starts)?);
        let pavement = &glb["accessors"][0];
        assert!(pavement["min"][0].as_f64().unwrap() < -100.);
        assert!((pavement["min"][1].as_f64().unwrap() - 140.045).abs() < 0.001);
        assert!(
            glb["images"]
                .as_array()
                .unwrap()
                .iter()
                .all(|image| image["bufferView"].is_number())
        );
        Ok(())
    }

    #[test]
    fn unusable_inputs_do_not_publish_a_start() {
        assert!(departures(br#"{"elements":[]}"#, 0., 0.).is_err());
        assert!(departures(br#"{"elements":[]}"#, 100., 0.).is_err());
        assert!(dynamic(b"{}", 0., 0., f32::NAN).is_err());
    }
}
