//! Survey layers and individual road cells.
use super::read_json;
use crate::store::digest;
use anyhow::{Context, Result, ensure};
use serde_json::{Value, json};
use std::{fs, path::Path};

pub(super) fn layers(source: &Path, tiled_streets: bool) -> Vec<String> {
    [
        "landmark.glb",
        "skyline.glb",
        "streets.glb",
        "trees.glb",
        "parked.glb",
        "parking.glb",
        "sports.glb",
        "river.glb",
        "garage.glb",
        "signs.glb",
        "aeroways.glb",
        "rail.glb",
        "horizon.glb",
    ]
    .into_iter()
    .filter(|name| !tiled_streets || *name != "streets.glb")
    .filter(|name| source.join(name).is_file())
    .map(String::from)
    .collect()
}

pub(super) fn bind_layers(dir: &Path, map: &mut Value, layers: &Value) -> Result<()> {
    for layer in layers.as_array().context("Missing survey layers")? {
        let name = layer.as_str().context("Invalid survey layer")?;
        map["hashes"][name] = json!(digest(&fs::read(dir.join(name))?));
    }
    map["layers"] = layers.clone();
    Ok(())
}

pub(super) fn add_actors(
    source: &Path,
    person: &Path,
    district: &mut Value,
    files: &mut Vec<String>,
) -> Result<()> {
    #[derive(serde::Deserialize)]
    struct Activity {
        routes: Vec<Route>,
    }
    #[derive(serde::Deserialize)]
    struct Route {
        walk: bool,
    }
    let activity: Activity = serde_json::from_slice(&fs::read(source.join("activity.json"))?)?;
    files.push("activity.json".into());
    let mut actors = Vec::new();
    if activity.routes.iter().any(|r| r.walk) {
        // Walker is shared across worlds and already packaged by Lab.
        let bytes = fs::read(person).with_context(|| person.display().to_string())?;
        district["hashes"]["Person.glb"] = json!(digest(&bytes));
        actors.push("Person.glb");
    }
    if activity.routes.iter().any(|r| !r.walk) {
        let path = source.join("vehicle.glb");
        let bytes = fs::read(&path).with_context(|| path.display().to_string())?;
        district["hashes"]["vehicle.glb"] = json!(digest(&bytes));
        actors.push("vehicle.glb");
        files.push("vehicle.glb".into());
    }
    district["actors"] = json!(actors);
    Ok(())
}

#[test]
fn actor_files_follow_route_roles_in_stable_order() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let source = dir.path();
    let person = source.join("Person.glb");
    let install = |walk: &[bool]| -> Result<Value> {
        let routes = walk.iter().map(|w| json!({"walk":w})).collect::<Vec<_>>();
        fs::write(
            source.join("activity.json"),
            serde_json::to_vec(&json!({ "routes":routes }))?,
        )?;
        let mut district = json!({});
        let mut files = vec![];
        add_actors(source, &person, &mut district, &mut files)?;
        assert_eq!(files.len(), 1 + usize::from(walk.contains(&false)));
        assert!(!files.iter().any(|f| f == "Person.glb"));
        Ok(district)
    };
    assert_eq!(install(&[])?["actors"], json!([]));
    assert!(install(&[true]).is_err());
    fs::write(&person, b"walker")?;
    assert_eq!(install(&[true])?["actors"], json!(["Person.glb"]));
    assert!(install(&[false]).is_err());
    fs::write(source.join("vehicle.glb"), b"car")?;
    let map = install(&[false, true, false])?;
    assert_eq!(map, install(&[true, false])?);
    assert_eq!(map["actors"], json!(["Person.glb", "vehicle.glb"]));
    assert_eq!(map["hashes"]["Person.glb"], digest(b"walker"));
    assert_eq!(map["hashes"]["vehicle.glb"], digest(b"car"));
    fs::write(&person, b"replacement")?;
    assert_ne!(map, install(&[false, true])?);
    Ok(())
}

pub(super) fn add_streets(
    source: &Path,
    district: &mut Value,
    files: &mut Vec<String>,
) -> Result<()> {
    let index = read_json(&source.join("street-tiles.json"))?;
    let tiles = index.as_array().context("Invalid street tile manifest")?;
    ensure!(!tiles.is_empty(), "Empty street tile manifest");
    for tile in tiles {
        let name = tile["id"].as_str().context("Missing street tile name")?;
        ensure!(
            name.starts_with("roads-")
                && name.ends_with(".glb")
                && Path::new(name).file_name().and_then(|s| s.to_str()) == Some(name)
                && tile["near"] == name
                && tile["far"] == name
                && !files.iter().any(|f| f == name),
            "Invalid or duplicate street tile {name}"
        );
        let mut entry = json!({"id":name, "near":name, "far":name});
        for (low, high) in [("minX", "maxX"), ("minY", "maxY"), ("minZ", "maxZ")] {
            let a = tile[low].as_f64().context("Missing lower street bound")?;
            let b = tile[high].as_f64().context("Missing upper street bound")?;
            ensure!(a <= b, "Inverted bounds on {name}");
            entry[low] = tile[low].clone();
            entry[high] = tile[high].clone();
        }
        let hash = digest(&fs::read(source.join(name))?);
        ensure!(tile["sha256"] == hash, "Mismatched street tile {name}");
        district["hashes"][name] = json!(hash);
        district["tiles"]
            .as_array_mut()
            .context("Missing terrain tiles")?
            .push(entry);
        files.push(name.to_owned());
    }
    Ok(())
}

#[test]
fn street_cells_follow_ground_and_reject_invalid_updates() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let root = dir.path();
    let name = "roads-0-0.glb";
    fs::write(root.join(name), b"bytes")?;
    let tile = json!({"id":name, "near":name, "far":name, "sha256":digest(b"bytes"),
        "minX":-1,"maxX":4,"minY":3,"maxY":3,"minZ":2,"maxZ":6});
    let install = |tiles: Value| -> Result<Value> {
        fs::write(root.join("street-tiles.json"), serde_json::to_vec(&tiles)?)?;
        let mut district = json!({"tiles":[{"id":"ground"}]});
        let mut files = Vec::new();
        add_streets(root, &mut district, &mut files)?;
        assert_eq!(files, [name]);
        Ok(district)
    };
    let district = install(json!([tile]))?;
    assert_eq!(district["tiles"][0]["id"], "ground");
    assert_eq!(district["tiles"][1]["near"], name);
    assert_eq!(district["hashes"][name], digest(b"bytes"));
    assert!(install(json!([tile, tile])).is_err());
    let mut inverted = tile.clone();
    inverted["minY"] = json!(4);
    assert!(install(json!([inverted])).is_err());
    fs::write(root.join(name), b"other")?;
    assert!(install(json!([tile])).is_err());
    Ok(())
}
