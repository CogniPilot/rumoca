//! Associate the mapped building with its own aircraft access before paging.
//! Only the use and the selected entrance point belong in the parcel recipe.
use super::{Collection, Input, polygons};
use crate::{
    rules,
    sites::{TAPAWINGO, mercator},
};
use anyhow::Result;
use geo::{Area, Distance, Euclidean, LineString, MinimumRotatedRect, Point, Polygon};
use glam::Vec2;
use std::{collections::BTreeMap, fs, path::Path};

#[derive(Default)]
pub(super) struct Pavement {
    pub(super) aprons: Vec<Polygon<f32>>,
    pub(super) taxis: Vec<LineString<f32>>,
}

struct Face {
    target: [f32; 2],
    width: f64,
    reach: f64,
    score: f64,
}

fn role(name: &str) -> f64 {
    match name {
        "hangar" => 1.,
        "terminal" | "airport_terminal" => 2.,
        _ => 0.,
    }
}

impl Pavement {
    pub(super) fn read(path: &Path) -> Result<Self> {
        let data: Collection = serde_json::from_slice(&fs::read(path)?)?;
        let mut pavement = Self::default();
        for row in data.features {
            match row.properties.get("aeroway").map(String::as_str) {
                Some("apron") => {
                    for p in polygons(row.geometry)? {
                        let ring = |r| LineString::from(TAPAWINGO.ring(r));
                        pavement.aprons.push(Polygon::new(
                            ring(p.exterior()),
                            p.interiors().iter().map(ring).collect(),
                        ));
                    }
                }
                Some("taxiway") if row.geometry["type"] == "LineString" => {
                    let path: Vec<[f64; 2]> =
                        serde_json::from_value(row.geometry["coordinates"].clone())?;
                    let positions = path
                        .into_iter()
                        .map(|p| {
                            let [x, y] = mercator(p);
                            TAPAWINGO.local(x, y)
                        })
                        .collect::<Vec<_>>();
                    if positions.len() > 1 {
                        pavement.taxis.push(positions.into());
                    }
                }
                _ => (),
            }
        }
        Ok(pavement)
    }

    fn access(&self, poly: &Polygon<f32>) -> Option<Face> {
        let sign = poly.signed_area().signum();
        poly.exterior()
            .lines()
            .filter_map(|edge| {
                let a = Vec2::new(edge.start.x, edge.start.y);
                let b = Vec2::new(edge.end.x, edge.end.y);
                let width = (a - b).length();
                let out = -(b - a).try_normalize()?.perp() * sign;
                let target = (a + b) * 0.5 + out;
                let p = Point::new(target.x, target.y);
                let apron = self
                    .aprons
                    .iter()
                    .map(|q| Euclidean.distance(&p, q))
                    .fold(1e6, f32::min);
                let taxi = self
                    .taxis
                    .iter()
                    .map(|q| Euclidean.distance(&p, q))
                    .fold(1e6, f32::min);
                let [score, reach] =
                    rules::hangar_access::evaluate([width, apron, taxi].map(f64::from));
                Some(Face {
                    target: target.to_array(),
                    width: width.into(),
                    reach,
                    score,
                })
            })
            .min_by(|a, b| a.score.total_cmp(&b.score))
    }

    pub(super) fn classify(&self, input: &mut Input, tags: &BTreeMap<String, String>) {
        let tag = |key: &str| tags.get(key).map(String::as_str).unwrap_or_default();
        let tagged = role(tag("aeroway")).max(role(tag("building")));
        let named = tag("name")
            .to_lowercase()
            .split(|c: char| !c.is_alphanumeric())
            .map(role)
            .fold(0., f64::max);
        let plain = input.program == 0
            && tag("name").is_empty()
            && tag("amenity").is_empty()
            && tag("aeroway").is_empty()
            && matches!(tag("building"), "yes" | "industrial" | "warehouse" | "shed");
        if !plain && named == 0. && tagged == 0. {
            return;
        }
        let poly = Polygon::new(input.outline.clone().into(), vec![]);
        let Some(face) = self.access(&poly) else {
            return;
        };
        let coverage = poly
            .minimum_rotated_rect()
            .map_or(0., |r| input.area / f64::from(r.unsigned_area()).max(1.));
        let [program] = rules::hangar_survey::evaluate([
            tagged,
            named,
            f64::from(plain),
            face.reach,
            face.width,
            input.area,
            coverage,
        ]);
        if program > 0. {
            input.program = program as u8;
            input.street = (face.reach < 1e6).then_some(face.target);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn hangar_faces_apron_for_either_footprint_winding() {
        let mut plane = Pavement::default();
        plane.aprons.push(Polygon::new(
            vec![[5., 0.], [5., 50.], [-5., 50.], [-5., 0.]].into(),
            vec![],
        ));
        let mut p = vec![[5., 0.], [45., 0.], [45., 25.], [5., 25.]];
        for _ in 0..2 {
            let face = plane
                .access(&Polygon::new(p.clone().into(), vec![]))
                .unwrap();
            assert_eq!(face.target, [4., 12.5]);
            assert_eq!(face.reach, 0.);
            p.reverse();
        }
    }
    #[test]
    fn hangar_names_need_aircraft_access_and_explicit_terminals_take_priority() {
        let use_for = |tag, named, plain, reach| {
            rules::hangar_survey::evaluate([tag, named, plain, reach, 32., 520., 0.96])[0]
        };
        assert_eq!(use_for(0., 1., 0., 600.), 0.);
        assert_eq!(use_for(0., 1., 0., 24.), 4.);
        assert_eq!(use_for(0., 0., 1., 1.), 4.);
        assert_eq!(use_for(0., 0., 1., 27.), 0.);
        assert_eq!(use_for(2., 1., 0., 1.), 5.);
    }
}
