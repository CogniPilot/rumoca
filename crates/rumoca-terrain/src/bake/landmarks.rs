//! An index over the single rendered instance, never an extra draw request.
use super::{Feature, labels::Labels, mesh, owner};
use crate::{
    Site,
    rules::{landmark_catalog, landmark_level, landmark_match},
    store::{self, Store},
};
use anyhow::{Result, ensure};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{collections::BTreeMap, path::Path};

pub(crate) fn references() -> &'static [[f64; 6]] {
    let [count] = landmark_catalog::evaluate([]);
    let index = landmark_catalog::model::p_slot("entries").unwrap();
    landmark_catalog::model::DEFAULT_P[index..index + 6 * count as usize]
        .as_chunks()
        .0
}

pub(crate) fn identify(area: u64, q: u64, lon: f64, lat: f64) -> Option<(String, u8)> {
    let east = 6378137. * lon.to_radians();
    let north = 6378137. * lat.to_radians().tan().asinh();
    lookup(area, q, [east, north])
}

fn lookup(element: u64, q: u64, [x, y]: [f64; 2]) -> Option<(String, u8)> {
    references()
        .iter()
        .find_map(|&[wiki, osm, lon, lat, tolerance, product]| {
            let [accepted] = landmark_match::evaluate([
                element as f64,
                q as f64,
                x,
                y,
                osm,
                wiki,
                lon,
                lat,
                tolerance,
            ]);
            (accepted > 0.).then(|| (format!("Q{wiki}"), product as u8))
        })
}

#[derive(Serialize, Deserialize)]
struct Variant {
    tile: [usize; 3],
    geometry: String,
}

#[derive(Serialize, Deserialize)]
pub(crate) struct Landmark {
    footprint: String,
    anchor: [f32; 3],
    collision: String,
    variants: Vec<Variant>,
}

pub(super) fn publish(
    store: &Store,
    site: &Site,
    labels: &Labels,
    features: &mut [Feature],
) -> Result<BTreeMap<String, Landmark>> {
    let [w, s, e, n] = site.bounds;
    let mut instances = BTreeMap::new();
    for f in features {
        let Some(id) = f.record["id"].as_str() else {
            continue;
        };
        let Some(area) = id.strip_prefix('a').and_then(|s| s.parse().ok()) else {
            continue;
        };
        let q = labels
            .wikidata
            .get(id)
            .and_then(|s| s.strip_prefix('Q')?.parse().ok())
            .unwrap_or(0);
        let [u, v] = f.uv;
        let (x, y) = (w + u * (e - w), n - v * (n - s));
        let Some((key, 1)) = lookup(area, q, [x, y]) else {
            continue;
        };
        if f.input.court.is_none() {
            continue;
        }
        let [east, north] = site.local(x, y);
        let b = &f.body;
        let collision = store
            .json(&json!({"outline":b.outline,"holes":b.holes,"base":b.base,"height":b.height}))?;
        let mut variants = vec![];
        for requested in [2, 3] {
            let [lod] = landmark_level::evaluate([requested as f64, 1., 1., 1.]);
            let level = lod as usize;
            let [i, j] = owner(f.uv, level);
            variants.push(Variant {
                tile: [level, i, j],
                geometry: store.put("glb.gz", &mesh(&[f], level)?)?,
            });
        }
        let item = Landmark {
            footprint: id.into(),
            anchor: [east, north, b.base],
            collision,
            variants,
        };
        ensure!(
            instances.insert(key.clone(), item).is_none(),
            "Duplicate landmark {key}"
        );
        f.record["landmark"] = json!(key);
    }
    Ok(instances)
}

pub(crate) fn verify(dir: &Path, region: &Value) -> Result<()> {
    let Some(catalog) = region.get("landmarks") else {
        return Ok(());
    };
    for (key, entry) in serde_json::from_value::<BTreeMap<String, Landmark>>(catalog.clone())? {
        let [coarse, fine] = entry.variants.as_slice() else {
            anyhow::bail!("Missing variants for {key}");
        };
        let [level, x, y] = fine.tile;
        ensure!(
            level == 3 && x < 8 && y < 8 && coarse.tile == [2, x / 2, y / 2],
            "Inconsistent tile ownership for {key}"
        );
        store::object(dir, &entry.collision, "json")?;
        for variant in entry.variants {
            store::object(dir, &variant.geometry, "glb.gz")?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn identity_requires_consistent_tags_and_nearby_anchor() {
        let gate = Some(("Q44440".into(), 2));
        assert_eq!(identify(903943, 0, -122.4786, 37.8197), gate);
        assert_eq!(identify(0, 44440, -122.4786, 37.8197), gate);
        assert_eq!(identify(903943, 9202, -122.4786, 37.8197), None);
        assert_eq!(identify(0, 44440, -122.4, 37.8197), None);
        assert_eq!(identify(0, 0, -122.4786, 37.8197), None);
        assert_eq!(
            identify(65930824, 9202, -74.0444, 40.6892),
            Some(("Q9202".into(), 0))
        );
        assert_eq!(
            identify(566547168, 0, -86.89389, 40.41889),
            Some(("Q7808868".into(), 1))
        );
    }

    #[test]
    fn replacement_needs_geometry_and_collision() {
        let select = landmark_level::evaluate;
        assert_eq!(select([3., 1., 1., 1.]), [3.]);
        assert_eq!(select([3., 1., 0., 1.]), [2.]);
        assert_eq!(select([2., 1., 1., 1.]), [2.]);
        assert_eq!(select([3., 0., 0., 1.]), [0.]);
        assert_eq!(select([3., 1., 1., 0.]), [0.]);
    }
}
