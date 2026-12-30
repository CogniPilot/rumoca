use super::*;
use crate::launch::{fidelity::Label, options::Options};
use clap::Parser;
use serde_json::{Value, json};

fn host(folder: &Path) -> Host {
    Options::parse_from([
        "rumoca-lab-bevy".as_ref(),
        "--sessions".as_ref(),
        folder.as_os_str(),
    ])
    .host
}

fn target(spawn: &str) -> Manifest {
    Manifest {
        schema: 1,
        world: "Pack.Worlds.City.World".into(),
        entity: "Drone".into(),
        spawn: spawn.into(),
        links: vec!["Rotor".into()],
        scene: "model PlacementScene\n  extends Pack.Worlds.City.Flight;\nend PlacementScene;\n"
            .into(),
        ..Default::default()
    }
}

fn indexed(folder: &Path, placement: &Manifest, bytes: &[u8]) -> Value {
    let hash = digest(bytes);
    fs::write(folder.join(format!("{hash}.rumsim")), bytes).unwrap();
    let mut row = serde_json::to_value(placement).unwrap();
    row["sha256"] = json!(hash);
    row["bytes"] = json!(bytes.len());
    row
}

fn index(folder: &Path, rows: &[Value]) {
    let data = json!({"version":"1234567890abcdef", "placements":rows});
    fs::write(folder.join("index.json"), data.to_string()).unwrap();
}

#[test]
fn catalog_and_standalone_manifests_distinguish_shared_scenes() {
    let dir = tempfile::tempdir().unwrap();
    let folder = dir.path();
    let host = host(folder);
    let mut medium = target("stairs");
    medium.fidelity = Some(Label {
        id: "medium".into(),
        label: "Medium".into(),
        detail: String::new(),
    });
    let mut placements = [target("door"), target("stairs"), medium];
    validate_placements(&placements).unwrap();
    // The session packer test loads these same manifest filenames.
    let names = [
        "c6cf7a6430d74b33ea34272b92f57b9fc1df0ffc1f6cb3c221801ad0fbff86e1.json",
        "58165eaf42cbae3479e0dbb77f7bdf3168546c54d275cd4d07a6c1a4d3f67144.json",
        "dc24c528e3daa4d173f7a25f35f3f67efb2ca891a4f4d5466a986b21937b1946.json",
    ];
    let artifact = folder.join("input.rumsim");
    for (placement, name) in placements.iter_mut().zip(names) {
        fs::write(&artifact, name).unwrap();
        publish(folder, &artifact, placement).unwrap();
        assert!(folder.join(name).is_file());
    }
    for (placement, name) in placements.iter().zip(names) {
        let image = Image::installed(&host, placement).unwrap().unwrap();
        assert_eq!(image.bytes().unwrap(), name.as_bytes());
    }
    let mut duplicate = target("door");
    duplicate.scene.push_str("// different source");
    assert!(validate_placements(&[target("door"), duplicate]).is_err());
}

#[test]
fn legacy_manifest_only_owns_its_original_spawn() {
    let dir = tempfile::tempdir().unwrap();
    let folder = dir.path();
    let host = host(folder);
    let mut door = target("door");
    let mut stairs = target("stairs");
    let legacy = folder.join(format!("{}.json", digest(door.scene.as_bytes())));
    let artifact = folder.join("input.rumsim");
    fs::write(&artifact, b"door").unwrap();
    publish(folder, &artifact, &mut door).unwrap();
    fs::rename(door.entry(folder).unwrap(), &legacy).unwrap();
    assert!(Image::installed(&host, &stairs).unwrap().is_none());
    fs::write(&artifact, b"stairs").unwrap();
    publish(folder, &artifact, &mut stairs).unwrap();
    assert_eq!(door.entry(folder).unwrap(), legacy);
    assert_eq!(
        Image::installed(&host, &door)
            .unwrap()
            .unwrap()
            .bytes()
            .unwrap(),
        b"door"
    );
    assert_eq!(
        Image::installed(&host, &stairs)
            .unwrap()
            .unwrap()
            .bytes()
            .unwrap(),
        b"stairs"
    );
}

#[test]
fn indexed_launch_and_planning_select_the_same_native_image_for_shared_scenes() {
    let dir = tempfile::tempdir().unwrap();
    let folder = dir.path();
    let host = host(folder);
    let selected = target("door");
    let other = indexed(folder, &target("stairs"), b"stairs");
    let mut door = indexed(folder, &selected, b"door");
    door["browser"] = json!({"sha256":digest(b"browser"),"bytes":7});
    let mut variant = indexed(folder, &selected, b"variant");
    variant["fidelity"] = json!({"id":"medium","label":"Medium"});
    index(folder, &[other, variant, door]);
    let image = Image::for_plan(&host, &selected).unwrap();
    assert_eq!(image.bytes().unwrap(), b"door");
    let binding = Binding::Missing(vec![]);
    let direct = command(&host, &selected, folder, &binding, None).unwrap();
    assert_eq!(direct.get_args().last().unwrap(), image.path.as_os_str());
    assert!(
        Image::installed(&host, &target("unlisted"))
            .unwrap()
            .is_none()
    );
}

#[test]
fn index_rejects_ambiguous_stale_or_corrupt_placements() {
    let dir = tempfile::tempdir().unwrap();
    let folder = dir.path();
    let host = host(folder);
    let selected = target("park");
    let row = indexed(folder, &selected, b"park");
    let invalid = json!({"version":"unknown","placements":[row]});
    fs::write(folder.join("index.json"), invalid.to_string()).unwrap();
    assert!(Image::installed(&host, &selected).is_err());
    index(folder, &[row.clone(), row.clone()]);
    assert!(Image::installed(&host, &selected).is_err());
    for (field, value) in [
        ("schema", json!(2)),
        ("scene", json!("different")),
        ("links", json!([])),
        ("positionEnu", json!([1, 2, 3])),
        ("sha256", json!("../other")),
        ("bytes", json!(42)),
        ("sha256", json!(digest(b"door"))),
    ] {
        let mut bad = row.clone();
        bad[field] = value;
        index(folder, &[bad]);
        let result = Image::installed(&host, &selected)
            .and_then(|image| image.map(|image| image.bytes()).transpose());
        assert!(result.is_err(), "{field}");
    }
    index(folder, &[row]);
    fs::write(folder.join(format!("{}.rumsim", digest(b"park"))), b"xxxx").unwrap();
    assert!(Image::for_plan(&host, &selected).unwrap().bytes().is_err());
}

#[test]
fn standalone_manifest_keeps_its_hash_checks_and_precedence() {
    let dir = tempfile::tempdir().unwrap();
    let folder = dir.path();
    let host = host(folder);
    let mut selected = target("bridge");
    let artifact = folder.join("input.rumsim");
    fs::write(&artifact, b"bridge").unwrap();
    publish(folder, &artifact, &mut selected).unwrap();
    fs::write(folder.join("index.json"), b"invalid").unwrap();
    let image = Image::installed(&host, &selected).unwrap().unwrap();
    assert_eq!(image.bytes().unwrap(), b"bridge");
    fs::write(&image.path, b"bypass").unwrap();
    assert!(image.command(&host).is_err());
}
