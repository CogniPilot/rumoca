//! Shared model per survey and one verified, compressed input per district.
use super::{District, Result};
use flate2::read::GzDecoder;
use rumoca_terrain::CityBuilder;
use sha2::{Digest, Sha256};
use std::{
    fs,
    io::Read,
    path::{Path, PathBuf},
    sync::Arc,
};

#[derive(Clone)]
pub(super) struct Recipe {
    builder: Arc<CityBuilder>,
    input: Resource,
}

#[derive(Clone)]
struct Resource {
    path: PathBuf,
    digest: Option<String>,
}

fn verify(path: &Path, digest: Option<&str>, data: &[u8]) -> Result<()> {
    if let Some(hash) = digest
        && format!("{:x}", Sha256::digest(data)) != hash
    {
        return Err(format!("Terrain data mismatch for {}", path.display()).into());
    }
    Ok(())
}

pub(super) fn read_index(path: &Path, digest: Option<&str>) -> Result<District> {
    let bytes = fs::read(path)?;
    verify(path, digest, &bytes)?;
    Ok(serde_json::from_slice(&bytes)?)
}

impl Resource {
    fn read(&self) -> Result<Vec<u8>> {
        let raw = fs::read(&self.path)?;
        let data = if raw.starts_with(&[0x1f, 0x8b]) {
            let mut decoded = Vec::new();
            GzDecoder::new(raw.as_slice()).read_to_end(&mut decoded)?;
            decoded
        } else {
            raw
        };
        verify(&self.path, self.digest.as_deref(), &data)?;
        Ok(data)
    }

    fn rows<const N: usize>(&self) -> Result<Vec<[f64; N]>> {
        let data = self.read()?;
        let (words, tail) = data.as_chunks::<4>();
        let (rows, extra) = words.as_chunks::<N>();
        if !tail.is_empty() || !extra.is_empty() {
            return Err(format!("Truncated contact data in {}", self.path.display()).into());
        }
        let mut decoded = Vec::with_capacity(rows.len());
        for row in rows {
            let values = row.map(|bytes| f64::from(f32::from_le_bytes(bytes)));
            if !values.iter().all(|v| v.is_finite()) {
                return Err(format!("Invalid contact data in {}", self.path.display()).into());
            }
            decoded.push(values);
        }
        Ok(decoded)
    }
}

impl Recipe {
    pub(super) fn generate(&self, near: bool) -> Result<Vec<u8>> {
        Ok(self.builder.generate(&self.input.read()?, near)?)
    }
}

pub(super) fn read_tile(mut path: PathBuf, digest: Option<String>) -> Result<Vec<u8>> {
    if !path.try_exists()? && path.extension().is_some_and(|ext| ext == "glb") {
        path.add_extension("gz");
    }
    Resource { path, digest }.read()
}

#[test]
fn verify_pinned_mesh_before_conversion() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("surface.glb");
    let hash = format!("{:x}", Sha256::digest(b"original"));
    fs::write(&path, b"original")?;
    assert_eq!(read_tile(path.clone(), Some(hash.clone()))?, b"original");
    fs::write(&path, b"stale")?;
    assert!(read_tile(path, Some(hash)).is_err());
    Ok(())
}

pub(super) fn connect(source: &Path, district: &mut District) -> Result<Option<Vec<u8>>> {
    let resource = |name: &str| -> Result<Resource> {
        if Path::new(name).file_name().and_then(|s| s.to_str()) != Some(name) {
            return Err(format!("Invalid district resource {name}").into());
        }
        // Legacy local packs predate the digest table. Once present it must
        // cover every requested input, just as in the web worker.
        let digest = district
            .hashes
            .as_ref()
            .map(|hashes| {
                hashes
                    .get(name)
                    .cloned()
                    .ok_or_else(|| format!("Missing terrain digest for {name}"))
            })
            .transpose()?;
        Ok(Resource {
            path: source.join(name),
            digest,
        })
    };
    if let Some(name) = &district.shore {
        let triangles = resource(name)?.rows::<6>()?;
        if triangles.is_empty() || !district.water_triangles.is_empty() {
            return Err("Expected one nonempty shoreline layer".into());
        }
        district.water_triangles = triangles
            .into_iter()
            .map(|[ax, ay, bx, by, cx, cy]| [[ax, ay], [bx, by], [cx, cy]])
            .collect();
    }
    if let Some(name) = &district.contacts {
        let mut boxes = resource(name)?.rows::<7>()?.into_iter();
        for tile in &mut district.tiles {
            if !tile.obstacles.is_empty() || tile.box_count > boxes.len() {
                return Err("Invalid packed scenery tile".into());
            }
            tile.obstacles = boxes.by_ref().take(tile.box_count).collect();
        }
        if boxes.next().is_some() {
            return Err("Unassigned scenery boxes".into());
        }
    } else if district.tiles.iter().any(|tile| tile.box_count > 0) {
        return Err("Missing scenery contacts".into());
    }
    let routes = if let Some(name) = &district.activity {
        let file = resource(name)?;
        if file.digest.is_none() {
            return Err(format!("Missing terrain digest for {name}").into());
        }
        Some(file.read()?)
    } else {
        None
    };
    let Some(model) = district.model.as_deref() else {
        if district.tiles.iter().any(|tile| tile.recipe.is_some()) {
            return Err("Missing district model".into());
        }
        return Ok(routes);
    };
    let builder = Arc::new(CityBuilder::new(&resource(model)?.read()?)?);
    for tile in &mut district.tiles {
        if let Some(name) = &tile.recipe {
            tile.generator = Some(Recipe {
                builder: builder.clone(),
                input: resource(name)?,
            });
        }
    }
    Ok(routes)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::launch::catalog::{Item, TileLayer, read_survey};
    use flate2::{Compression, write::GzEncoder};
    use serde_json::json;
    use std::io::Write;

    fn digest(bytes: &[u8]) -> String {
        format!("{:x}", Sha256::digest(bytes))
    }

    const MESH: &[u8] = b"glTF\x02\0\0\0\x30\0\0\0\x1c\0\0\0JSON{\"asset\":{\"version\":\"2.0\"}} ";

    #[test]
    fn indexed_layers_verify_decoded_meshes_on_use_before_conversion() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let dir = temp.path();
        let index = serde_json::to_vec(&json!({
            "tiles":[], "layers":["river.glb"],
            "hashes":{"river.glb":digest(MESH)}
        }))?;
        let mut item: Item = serde_json::from_value(json!({
            "preview":{"tiles":"tiles.json","terrainId":digest(&index),"layers":["river.glb"]}
        }))?;
        fs::write(dir.join("tiles.json"), index)?;
        let mut zip = GzEncoder::new(Vec::new(), Compression::fast());
        zip.write_all(MESH)?;
        fs::write(dir.join("river.glb.gz"), zip.finish()?)?;
        read_survey(dir, dir, dir, &mut item)?;
        let key = Path::new(&item.files[0]);
        assert!(item.sources.read(key)?.is_some());
        // A stale uncompressed override must fail even if the gzip is still valid.
        fs::write(dir.join("river.glb"), b"stale")?;
        let err = item.sources.read(key).err().unwrap().to_string();
        assert!(err.contains("mismatch") && err.contains("river.glb"));
        Ok(())
    }

    #[test]
    fn indexed_layers_require_exact_order_and_digests_but_legacy_layers_are_optional() -> Result<()>
    {
        let temp = tempfile::tempdir()?;
        let dir = temp.path();
        let preview = json!({"tiles":"tiles.json","layers":["river.glb","trees.glb"]});
        let load = |index| -> Result<()> {
            let mut item: Item = serde_json::from_value(json!({"preview":preview}))?;
            fs::write(dir.join("tiles.json"), serde_json::to_vec(&index)?)?;
            read_survey(dir, dir, dir, &mut item)
        };
        let hashes = json!({"river.glb":digest(b"river"),"trees.glb":digest(b"trees")});
        let layers = &preview["layers"];
        load(json!({"tiles":[]}))?;
        assert!(load(json!({"tiles":[], "layers":null})).is_err());
        assert!(
            load(json!({"tiles":[], "layers":["trees.glb","river.glb"], "hashes":hashes})).is_err()
        );
        assert!(load(json!({"tiles":[], "layers":layers})).is_err());
        assert!(
            load(json!({"tiles":[], "layers":layers, "hashes":{"river.glb":hashes["river.glb"]}}))
                .is_err()
        );
        assert!(
            load(json!({"tiles":[], "layers":layers, "hashes":{"river.glb":"invalid"}})).is_err()
        );
        load(json!({"tiles":[], "layers":layers, "hashes":hashes}))?;
        Ok(())
    }

    #[test]
    fn terrain_id_binds_exact_index_bytes_before_loading_the_district() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let dir = temp.path();
        let index = br#"{"tiles": []}"#;
        let mut item: Item = serde_json::from_value(json!({
            "preview":{"tiles":"tiles.json","terrainId":digest(index)}
        }))?;
        fs::write(dir.join("tiles.json"), index)?;
        read_survey(dir, dir, dir, &mut item)?;
        // Equivalent JSON but a different publication.
        fs::write(dir.join("tiles.json"), br#"{"tiles":[]}"#)?;
        let error = read_survey(dir, dir, dir, &mut item)
            .unwrap_err()
            .to_string();
        assert!(error.contains("mismatch") && error.contains("tiles.json"));
        Ok(())
    }

    #[test]
    fn indexed_actors_match_routes_and_verify_each_pack_mesh_on_demand() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let dir = temp.path();
        let route = |id, walk| {
            json!({
                "id":id, "walk":walk, "speed":1, "offset":0,
                "activity":[1,1], "threshold":0, "points":[]
            })
        };
        let routes = serde_json::to_vec(&json!({"routes":[route(1,false),route(2,true)]}))?;
        fs::write(dir.join("activity.json"), &routes)?;
        let load = |index: &serde_json::Value| -> Result<Item> {
            let mut item: Item = serde_json::from_value(json!({
                "preview":{"tiles":"tiles.json","activity":"activity.json"}
            }))?;
            item.id = "Survey".into();
            fs::write(dir.join("tiles.json"), serde_json::to_vec(index)?)?;
            read_survey(dir, dir, dir, &mut item)?;
            Ok(item)
        };
        let index = json!({
            "tiles":[], "activity":"activity.json", "actors":["Person.glb","vehicle.glb"],
            "hashes":{"activity.json":digest(&routes), "Person.glb":digest(MESH), "vehicle.glb":digest(MESH)}
        });
        for names in [
            json!(null),
            json!([]),
            json!(["vehicle.glb", "Person.glb"]),
            json!(["Person.glb"]),
        ] {
            let mut wrong = index.clone();
            wrong["actors"] = names;
            assert!(load(&wrong).is_err());
        }
        let mut missing = index.clone();
        missing.as_object_mut().unwrap().remove("activity");
        assert!(load(&missing).is_err());
        let mut invalid = index.clone();
        invalid["hashes"]
            .as_object_mut()
            .unwrap()
            .remove("Person.glb");
        assert!(load(&invalid).is_err());
        invalid["hashes"]["Person.glb"] = json!(digest(MESH).to_uppercase());
        assert!(load(&invalid).is_err());

        let item = load(&index)?;
        let person =
            dir.join("modelica/packs/RumPakStd/Entities/Actor/Resources/Visualization/Momentum");
        fs::create_dir_all(&person)?;
        for (file, folder) in [("Person.glb", person.as_path()), ("vehicle.glb", dir)] {
            let path = folder.join(file);
            let key = PathBuf::from("Survey").join(file);
            fs::write(&path, MESH)?;
            assert!(item.sources.read(&key)?.is_some());
            fs::write(path, b"stale")?;
            let err = item.sources.read(&key).err().unwrap().to_string();
            assert!(err.contains("mismatch") && err.contains(file));
        }
        Ok(())
    }

    #[test]
    fn indexed_activity_uses_verified_decoded_routes_over_the_legacy_file() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let dir = temp.path();
        let routes = br#"{"routes":[]}"#;
        let write_routes = |bytes: &[u8]| -> Result<()> {
            let mut zip = GzEncoder::new(Vec::new(), Compression::fast());
            zip.write_all(bytes)?;
            fs::write(dir.join("activity.json.gz"), zip.finish()?)?;
            Ok(())
        };
        let index = serde_json::to_vec(&json!({
            "tiles":[], "activity":"activity.json.gz",
            "hashes":{"activity.json.gz":digest(routes)}
        }))?;
        let mut item: Item = serde_json::from_value(json!({
            "preview":{"tiles":"tiles.json","terrainId":digest(&index),"activity":"activity.json"}
        }))?;
        fs::write(dir.join("tiles.json"), index)?;
        fs::write(dir.join("activity.json"), b"stale")?;
        write_routes(routes)?;
        read_survey(dir, dir, dir, &mut item)?;
        assert!(item.activity.is_some());
        // A valid raw copy must not hide a changed or missing packed digest.
        fs::write(dir.join("activity.json"), routes)?;
        write_routes(br#"{"routes":[{"id":1}]}"#)?;
        let error = read_survey(dir, dir, dir, &mut item)
            .unwrap_err()
            .to_string();
        assert!(error.contains("mismatch") && error.contains("activity.json.gz"));
        item.preview.terrain_id = None;
        fs::write(
            dir.join("tiles.json"),
            br#"{"tiles":[],"activity":"activity.json.gz"}"#,
        )?;
        assert!(
            read_survey(dir, dir, dir, &mut item)
                .unwrap_err()
                .to_string()
                .contains("Missing terrain digest")
        );
        fs::write(dir.join("tiles.json"), br#"{"tiles":[]}"#)?;
        item.activity = None;
        read_survey(dir, dir, dir, &mut item)?;
        assert!(item.activity.is_some());
        Ok(())
    }

    #[test]
    fn packed_district_preserves_verified_banks_and_tile_order_without_a_model() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let water = [0f32, 0., 0.1, 0., 0., -2.].map(f32::to_le_bytes);
        let boxes =
            [1f32, 2., 0., 1., 2., 3., 0., 4., 5., 0., 1., 1., 1., 0.].map(f32::to_le_bytes);
        let mut zip = GzEncoder::new(Vec::new(), Compression::fast());
        zip.write_all(water.as_flattened())?;
        fs::write(dir.path().join("shore.gz"), zip.finish()?)?;
        fs::write(dir.path().join("boxes"), boxes.as_flattened())?;
        let mut map = json!({
            "shore":"shore.gz", "contacts":"boxes",
            "hashes":{"shore.gz":digest(water.as_flattened()), "boxes":digest(boxes.as_flattened())},
            "tiles":[
                {"minX":0,"minZ":0,"maxX":3,"maxZ":1,"near":"a","far":"b","boxCount":1},
                {"minX":3,"minZ":0,"maxX":6,"maxZ":1,"near":"c","far":"d","boxCount":1}
            ]
        });
        let mut district: District = serde_json::from_value(map.clone())?;
        connect(dir.path(), &mut district)?;
        assert_eq!(
            district.water_triangles,
            [[[0., 0.], [0.1_f32.into(), 0.], [0., -2.]]]
        );
        assert_eq!(district.tiles[0].obstacles[0][0], 1.);
        assert_eq!(district.tiles[1].obstacles[0][0], 4.);
        map["tiles"][1]["boxCount"] = json!(2);
        assert!(connect(dir.path(), &mut serde_json::from_value(map.clone())?).is_err());
        map["tiles"][1]["boxCount"] = json!(1);
        fs::write(dir.path().join("shore.gz"), b"damaged")?;
        assert!(
            connect(dir.path(), &mut serde_json::from_value(map)?)
                .unwrap_err()
                .to_string()
                .contains("mismatch")
        );
        Ok(())
    }

    #[test]
    fn verifies_weights_on_selection_and_decoded_parcels_on_demand() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let dir = temp.path();
        let weights = serde_json::to_vec(&json!({
            "mean":vec![0.;16], "scale":vec![1.;16],
            "baseline":vec![0.;8], "weights":vec![0.;144],
        }))?;
        let mut district: District = serde_json::from_value(json!({
            "model":"model.json",
            "hashes":{"model.json":digest(&weights), "input.gz":digest(b"[]")},
            "tiles":[{"minX":0,"minZ":0,"maxX":10,"maxZ":10,
                "near":"unused.glb","far":"far.glb","recipe":"input.gz"}]
        }))?;
        fs::write(dir.join("model.json"), b"{}")?;
        assert!(
            connect(dir, &mut district)
                .unwrap_err()
                .to_string()
                .contains("mismatch")
        );
        fs::write(dir.join("model.json"), weights)?;
        connect(dir, &mut district)?;
        let recipe = district.tiles[0].generator.as_ref().unwrap();
        let mut zip = GzEncoder::new(Vec::new(), Compression::fast());
        zip.write_all(b"[]")?;
        fs::write(dir.join("input.gz"), zip.finish()?)?;
        assert_eq!(recipe.input.read()?, b"[]");
        fs::write(dir.join("input.gz"), b"[ ]")?;
        assert!(
            recipe
                .generate(true)
                .unwrap_err()
                .to_string()
                .contains("mismatch")
        );
        district.hashes.as_mut().unwrap().remove("input.gz");
        assert!(connect(dir, &mut district).is_err());
        district.tiles[0].recipe = Some("../input.gz".into());
        district.hashes = None;
        assert!(connect(dir, &mut district).is_err());
        Ok(())
    }

    #[test]
    #[ignore = "requires installed native tile directory and matching offline terrain preview"]
    fn native_districts_match_offline_meshes() -> Result<()> {
        let source = PathBuf::from(std::env::var("RUMOCA_TERRAIN_TILES")?);
        let reference = PathBuf::from(std::env::var("RUMOCA_TERRAIN_REFERENCE")?);
        let mut district: District = serde_json::from_slice(&fs::read(source.join("tiles.json"))?)?;
        connect(&source, &mut district)?;
        let temp = tempfile::tempdir()?;
        let mut count = 0;
        for (i, tile) in district.tiles.iter_mut().enumerate().rev() {
            if tile.recipe.is_none() {
                continue;
            }
            tile.target = temp.path().to_owned();
            // Deliberately supply no prebuilt geometry or original source path.
            for (layer, file) in [(TileLayer::Far, &tile.far), (TileLayer::Near, &tile.near)] {
                let output = tile.stage("Survey", i, layer)()?;
                let expected = crate::assets::native_glb(fs::read(reference.join(file))?.into())?;
                assert_eq!(
                    digest(&fs::read(temp.path().join(output))?),
                    digest(&expected),
                    "{file}"
                );
                count += 1;
            }
        }
        assert!(count > 0);
        println!("{count} native meshes match offline references");
        Ok(())
    }
}
