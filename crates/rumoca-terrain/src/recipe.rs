//! A recipe references one trained model and carries only the optical features,
//! footprint geometry and placement needed to regenerate a single building tile.
pub(crate) use crate::parcel::Input;
use crate::{
    fit,
    store::{self, Store},
};
use anyhow::{Result, ensure};
use flate2::{Compression, read::GzDecoder, write::GzEncoder};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    fs,
    io::{Read, Write},
    path::Path,
};

// Bump when the inference, placement, material or mesh convention changes.
const VERSION: u32 = 1;
const SUFFIX: &str = "recipe.gz";

#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Recipe<T> {
    version: u32,
    model: String,
    region: String,
    tile: [usize; 3],
    buildings: Vec<T>,
}

pub(crate) fn write(
    store: &Store,
    model: &str,
    region: &str,
    tile: [usize; 3],
    mut buildings: Vec<&Input>,
) -> Result<String> {
    // A stable order also makes the generated vertex buffers independent of
    // the spatial index traversal used to discover these footprints.
    buildings.sort_unstable_by_key(|b| b.seed);
    ensure!(
        buildings
            .windows(2)
            .all(|pair| pair[0].seed != pair[1].seed),
        "Duplicate parcel seed"
    );
    let recipe = Recipe {
        version: VERSION,
        model: model.into(),
        region: region.into(),
        tile,
        buildings,
    };
    let mut zip = GzEncoder::new(Vec::new(), Compression::default());
    zip.write_all(&serde_json::to_vec(&recipe)?)?;
    store.put(SUFFIX, &zip.finish()?)
}

pub(crate) fn read(dir: &Path, key: &str) -> Result<Recipe<Input>> {
    let data = store::object(dir, key, SUFFIX)?;
    let mut bytes = Vec::new();
    GzDecoder::new(data.as_slice()).read_to_end(&mut bytes)?;
    let recipe: Recipe<Input> = serde_json::from_slice(&bytes)?;
    let [level, x, y] = recipe.tile;
    ensure!(
        recipe.version == VERSION,
        "Unsupported optical recipe version"
    );
    ensure!(
        (2..=3).contains(&level) && x < 1 << level && y < 1 << level,
        "Invalid building tile"
    );
    ensure!(
        recipe.buildings.windows(2).all(|p| p[0].seed < p[1].seed),
        "Invalid parcel order"
    );
    Ok(recipe)
}

impl Recipe<Input> {
    pub(crate) fn matches(&self, model: &Value, region: &Value, tile: [u64; 3]) -> bool {
        model == &self.model && region == &self.region && self.tile.map(|v| v as u64) == tile
    }

    fn generate(&self, model: &fit::Model) -> Result<Vec<u8>> {
        crate::parcel::generate_region(model, &self.buildings, self.tile[0] == 3, &self.region)
    }
}

pub fn export(root: &Path, key: &str, path: &Path) -> Result<()> {
    let dir = root.join("objects");
    let recipe = read(&dir, key)?;
    let weights = store::object(&dir, &recipe.model, "json")?;
    let model = fit::Model::decode(&weights)?;
    fs::write(path, recipe.generate(&model)?)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn parcel(seed: u64, x: f32) -> Input {
        Input {
            program: 0,
            proxy: None,
            court: None,
            garage: None,
            mapped: None,
            seed,
            district: [43, 111],
            area: 120.,
            outline: vec![[x, 0.], [x + 10., 0.], [x + 10., 12.], [x, 12.]],
            holes: vec![],
            street: Some([x + 5., -6.]),
            base: 201.,
            roof: [0.16, 0.15, 0.21],
            features: [1.; 16],
        }
    }

    fn weights(height: f64) -> Value {
        json!({"mean":vec![0.;16],"scale":vec![1.;16],"baseline":[height.ln(),0.,0.,0.,0.,0.,0.,0.],
            "weights":vec![0.;144]})
    }

    #[test]
    fn only_recipe_and_model_are_needed_and_parcel_order_is_canonical() -> Result<()> {
        let tmp = tempfile::tempdir()?;
        let store = Store::new(tmp.path())?;
        let model = store.json(&weights(8.))?;
        let (a, b) = (parcel(7, 0.), parcel(2, 15.));
        let output = tmp.path().join("out.glb");
        let key = write(&store, &model, "region", [3, 0, 0], vec![&a, &b])?;
        let reverse = write(&store, &model, "region", [3, 0, 0], vec![&b, &a])?;
        assert_eq!(key, reverse);
        assert_eq!(fs::read_dir(tmp.path().join("objects"))?.count(), 2);
        export(tmp.path(), &key, &output)?;
        let first = fs::read(&output)?;
        assert_eq!(&first[..4], b"glTF");
        export(tmp.path(), &reverse, &output)?;
        assert_eq!(first, fs::read(&output)?);
        let taller = store.json(&weights(17.))?;
        let other = write(&store, &taller, "region", [3, 0, 0], vec![&a, &b])?;
        assert_ne!(other, key);
        export(tmp.path(), &other, &output)?;
        assert_ne!(first, fs::read(&output)?);
        fs::write(tmp.path().join("objects").join(&model), b"modified")?;
        assert!(export(tmp.path(), &key, &output).is_err());
        Ok(())
    }

    #[test]
    fn district_replay_preserves_each_lod_and_rejects_duplicate_seeds() -> Result<()> {
        let model = fit::Model::decode(&serde_json::to_vec(&weights(8.))?)?;
        let inputs = [parcel(1, 1.), parcel(2, 22.)];
        let raw = serde_json::to_vec(&inputs)?;
        let replay: Vec<Input> = serde_json::from_slice(&raw)?;
        let generate = |near| crate::parcel::generate(&model, &replay, near);
        assert_ne!(generate(true)?, generate(false)?);
        for near in [true, false] {
            assert_eq!(
                generate(near)?,
                crate::parcel::generate(&model, &inputs, near)?
            );
        }
        assert!(crate::parcel::generate(&model, &[parcel(1, 1.), parcel(1, 2.)], false).is_err());
        Ok(())
    }

    #[test]
    fn dense_pages_keep_small_footprints_and_bound_expansion_reproducibly() -> Result<()> {
        let model = fit::Model::decode(&serde_json::to_vec(&weights(8.))?)?;
        let dense = |n| {
            (0..n)
                .map(|i| parcel(i, (i % 100) as f32 * 14.))
                .collect::<Vec<_>>()
        };
        let mut inputs = dense(2400);
        crate::parcel::fit_page(&mut inputs);
        assert_eq!(inputs.len(), 2400);
        assert!(crate::parcel::generate(&model, &inputs, true).is_err());
        assert!(crate::parcel::generate(&model, &inputs, false)?.starts_with(b"glTF"));
        assert!(crate::parcel::generate_near(&model, &inputs, 0., 0., 110.)?.starts_with(b"glTF"));
        let select = |mut rows: Vec<Input>| {
            for row in &mut rows {
                row.outline.resize(12, [0.; 2]);
                if row.seed == 4750 {
                    row.court = Some([59., 37.]);
                }
            }
            crate::parcel::fit_page(&mut rows);
            rows.into_iter().map(|p| p.seed).collect::<Vec<_>>()
        };
        let forward = select(dense(5000));
        let reverse = select(dense(5000).into_iter().rev().collect());
        assert_eq!(forward, reverse);
        assert!(forward.len() < 3000 && forward.contains(&4750));
        assert!(forward.windows(2).all(|p| p[0] < p[1]));
        Ok(())
    }

    #[test]
    fn garage_detail_uses_the_same_open_structure_across_district_lods() -> Result<()> {
        let model = fit::Model::decode(&serde_json::to_vec(&weights(8.))?)?;
        let mut input = parcel(1, 0.);
        input.garage = Some(crate::geometry::garage::Frame {
            origin: [0., 0., 201.],
            along: [1., 0.],
            length: 86.,
            span: 35.,
            height: 15.5,
            road: -0.2,
        });
        input.outline = vec![[0., 0.], [86., 0.], [86., 35.], [0., 35.]];
        let inputs: Vec<Input> = serde_json::from_slice(&serde_json::to_vec(&[input])?)?;
        for (east, near) in [(3., true), (650., false)] {
            let mesh = crate::parcel::generate_near(&model, &inputs, east, -12., 100.)?;
            assert_eq!(mesh, crate::parcel::generate(&model, &inputs, near)?);
            let (doc, _) = crate::preview::glb::decode(&mesh)?;
            let materials = doc["materials"].as_array().unwrap();
            assert!(
                materials
                    .iter()
                    .all(|m| m["name"].as_str().unwrap().contains("garage")
                        || m["name"] == "Interior traffic paint")
            );
            assert_eq!(doc["scenes"][0]["extras"]["roomLights"].is_array(), near);
        }
        Ok(())
    }

    fn occupied(doc: &Value, [x, y, z]: [f32; 3]) -> bool {
        let rows: Vec<[f32; 7]> =
            serde_json::from_value(doc["scenes"][0]["extras"]["interiorBoxes"].clone()).unwrap();
        rows.iter().any(|&[a, b, c, hx, hy, hz, angle]| {
            let (s, t) = angle.sin_cos();
            ((x - a) * t + (y - b) * s).abs() < hx
                && ((y - b) * t - (x - a) * s).abs() < hy
                && (z - c).abs() < hz
        })
    }

    #[test]
    fn focused_house_far_from_launch_preserves_the_flight_path_and_furnishings() -> Result<()> {
        let model = fit::Model::decode(&serde_json::to_vec(&weights(8.))?)?;
        let mut home = parcel(7, 1200.);
        home.mapped = Some([7.8, 2., 1.5]);
        home.street = None;
        home.proxy = Some(47);
        let draw =
            |x| crate::parcel::generate_near(&model, std::slice::from_ref(&home), x, -6., 130.);
        let near = draw(1205.)?;
        let (doc, _) = crate::preview::glb::decode(&near)?;
        let extras = &doc["scenes"][0]["extras"];
        assert_eq!(extras["replacedProxies"], json!([47]));
        assert!(extras["roomLights"].as_array().unwrap().len() >= 2);
        assert!(extras["interiorBoxes"].as_array().unwrap().len() > 30);
        assert_eq!(
            doc["extensionsRequired"],
            json!(["EXT_mesh_gpu_instancing"])
        );
        let house: crate::geometry::House =
            serde_json::from_value(doc["extras"]["houses"][0].clone())?;
        assert_eq!(house.storeys, 2);
        for x in [house.window, house.door] {
            assert!(!occupied(&doc, house.point(x, 0.1, 1.4)));
        }
        assert!(occupied(&doc, house.point(0.1, 0.1, 1.4)));
        assert!(occupied(&doc, house.point(house.door, 1., -0.1)));
        let (far, _) = crate::preview::glb::decode(&draw(0.)?)?;
        assert!(far["scenes"][0]["extras"]["replacedProxies"].is_null());
        assert_eq!(draw(1205.)?, near);
        Ok(())
    }

    #[test]
    fn streamed_hangar_has_a_clear_aircraft_door_and_solid_panes_without_fake_rooms() -> Result<()>
    {
        let model = fit::Model::decode(&serde_json::to_vec(&weights(8.))?)?;
        let mut hangar = parcel(7, 0.);
        hangar.proxy = Some(3);
        hangar.program = 4;
        hangar.outline = vec![[0., 0.], [20., 0.], [20., 16.], [0., 16.]];
        hangar.street = Some([10., -5.]);
        hangar.area = 320.;
        hangar.mapped = Some([7., 1., 1.]);
        let input = [hangar];
        for (x, near) in [(10., true), (900., false)] {
            let bytes = crate::parcel::generate_near(&model, &input, x, -8., 130.)?;
            let (doc, _) = crate::preview::glb::decode(&bytes)?;
            let mats = doc["materials"].as_array().unwrap();
            assert!(mats.iter().all(|m| m["extras"]["closedWindow"] != true));
            assert_eq!(
                near,
                mats.iter()
                    .any(|m| m["name"] == "Window glass" && m["alphaMode"] == "BLEND")
            );
            if near {
                let extras = &doc["scenes"][0]["extras"];
                assert_eq!(extras["replacedProxies"], json!([3]));
                assert!(extras["roomLights"].as_array().unwrap().len() >= 1);
                for y in [0.05, 3., 12.] {
                    assert!(!occupied(&doc, [10., y, 203.]));
                }
                assert!(occupied(&doc, [0.05, 8., 205.]));
                assert!(occupied(&doc, [10., 15.95, 203.]));
                assert!(occupied(&doc, [10., 8., 201.]));
                assert!(occupied(&doc, [10., 8., 207.]));
            }
        }
        Ok(())
    }

    #[test]
    fn key_pins_tile_seed_region_and_features() -> Result<()> {
        let tmp = tempfile::tempdir()?;
        let store = Store::new(tmp.path())?;
        let model = store.json(&weights(5.))?;
        let mut a = parcel(34, 0.);
        let key = write(&store, &model, "a", [2, 0, 0], vec![&a])?;
        assert_ne!(key, write(&store, &model, "a", [2, 0, 1], vec![&a])?);
        assert_ne!(key, write(&store, &model, "b", [2, 0, 0], vec![&a])?);
        assert!(write(&store, &model, "a", [2, 0, 0], vec![&a, &a]).is_err());
        a.seed = 35;
        assert_ne!(key, write(&store, &model, "a", [2, 0, 0], vec![&a])?);
        a.seed = 34;
        a.features[4] = 0.25;
        assert_ne!(key, write(&store, &model, "a", [2, 0, 0], vec![&a])?);
        let recipe = read(&tmp.path().join("objects"), &key)?;
        assert!(recipe.matches(&json!(model), &json!("a"), [2, 0, 0]));
        assert!(!recipe.matches(&json!(model), &json!("a"), [3, 0, 0]));
        let mut bad = weights(5.);
        bad["weights"] = json!([]);
        assert!(fit::Model::decode(&serde_json::to_vec(&bad)?).is_err());
        Ok(())
    }
}
