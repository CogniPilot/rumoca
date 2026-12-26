//! A prepared session is a trusted build of one exact placement, never a mutable checkpoint.
use super::{
    Catalog, Picker,
    binding::Binding,
    catalog::{Item, Point},
    options::Host,
    placements::Placement,
};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::{
    fs,
    io::{self, Write},
    path::{Path, PathBuf},
    process::Command,
};

#[derive(Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct Manifest {
    schema: u32,
    world: String,
    entity: String,
    spawn: String,
    position_enu: [f32; 3],
    heading: f32,
    preset: bool,
    links: Vec<String>,
    #[serde(default)]
    has_controls: bool,
    #[serde(default, rename = "panel", skip_serializing)]
    _legacy_panel: Option<serde::de::IgnoredAny>,
    scene: String,
    sha256: String,
}

fn digest(contents: &[u8]) -> String {
    format!("{:x}", Sha256::digest(contents))
}

fn entry(folder: &Path, source: &str) -> PathBuf {
    folder.join(format!("{}.json", digest(source.as_bytes())))
}

fn source_command(host: &Host, source: &str, folder: &Path, prepare: bool) -> io::Result<Command> {
    let path = folder.join("PlacementScene.mo");
    fs::write(&path, source)?;
    let mut solver = Command::new(&host.rumoca);
    solver.arg("sim");
    if prepare {
        solver.arg("prepare");
    }
    solver.arg(path).args(["-m", "PlacementScene"]);
    if let Some(library) = &host.modelica {
        solver.arg("--source-root").arg(library);
    } else {
        let root = host.root.join("modelica");
        for package in ["Rumoca", "packs/RumPakStd", "packs/RumPakCities"] {
            let path = root.join(package);
            if path.is_dir() {
                solver.arg("--source-root").arg(path);
            }
        }
    }
    Ok(solver)
}

fn selected(world: &Item, point: &Point, item: &Item) -> rumoca_bevy::Result<Manifest> {
    let binding = world
        .bindings
        .get(&item.id)
        .ok_or("No Modelica adapter for this placement")?;
    if let Binding::Missing(services) = binding {
        return Err(format!("Missing {}", services.join(", ")).into());
    }
    let preset = matches!(binding, Binding::Preset { .. });
    Ok(Manifest {
        schema: 1,
        world: world.model.clone(),
        entity: item.id.clone(),
        spawn: point.id.clone(),
        position_enu: point.position,
        heading: point.compass(),
        preset,
        links: item.links.clone(),
        has_controls: preset && item.panel.is_some(),
        _legacy_panel: None,
        scene: point.scene(binding)?,
        sha256: String::new(),
    })
}

pub fn prepare(catalog: &Catalog, picker: &Picker, folder: &Path) -> rumoca_bevy::Result<()> {
    let world = &catalog.worlds[picker.world];
    let point = &world.spawn_points[picker.point];
    let item = &catalog.entities[picker.entity];
    let scene = selected(world, point, item)?;
    fs::create_dir_all(folder)?;
    build(&catalog.host, folder, &mut [scene])
}

pub(super) fn catalog_sessions(
    catalog: &Catalog,
    placements: &[Placement],
    folder: &Path,
) -> rumoca_bevy::Result<()> {
    let mut scenes = Vec::new();
    for p in placements {
        let world = &catalog.worlds[p.world];
        let item = &catalog.entities[p.entity];
        match world.bindings.get(&item.id) {
            Some(Binding::Missing(_)) | None => continue,
            Some(_) => scenes.push(selected(world, &world.spawn_points[p.point], item)?),
        }
    }
    if scenes.is_empty() {
        return Err("No compatible Modelica sessions selected".into());
    }
    let mut keys = std::collections::BTreeSet::new();
    for m in &scenes {
        if !keys.insert(entry(folder, &m.scene)) {
            return Err(format!(
                "Duplicate session placement {}/{}/{}",
                m.world, m.spawn, m.entity
            )
            .into());
        }
    }
    fs::create_dir_all(folder)?;
    let total = scenes.len();
    println!(
        "Preparing {total} sessions from {} placements",
        placements.len()
    );
    // Keep the source unit and temporary artifacts bounded on large catalogs.
    for group in scenes.chunks_mut(8) {
        build(&catalog.host, folder, group)?;
    }
    Ok(())
}

fn build(host: &Host, folder: &Path, group: &mut [Manifest]) -> rumoca_bevy::Result<()> {
    let scratch = tempfile::tempdir_in(folder)?;
    let mut source = group[0].scene.clone();
    let mut targets = Vec::new();
    for (i, m) in group.iter().enumerate().skip(1) {
        let package = format!("Target{i}");
        source.push_str(&format!("package {package}\n{}end {package};\n", m.scene));
        targets.push(format!("{package}.PlacementScene"));
    }
    let artifact = |i: usize| scratch.path().join(format!("{i}.rumsim"));
    let mut solver = source_command(host, &source, scratch.path(), true)?;
    solver.arg("--output").arg(artifact(0));
    for (i, model) in targets.iter().enumerate() {
        let mut arg = std::ffi::OsString::from(format!("{model}="));
        arg.push(artifact(i + 1));
        solver.arg("--also").arg(arg);
    }
    let status = solver.status()?;
    if !status.success() {
        return Err(format!("Rumoca could not prepare sessions ({status})").into());
    }
    for (i, m) in group.iter_mut().enumerate() {
        publish(folder, &artifact(i), m)?;
    }
    Ok(())
}

fn publish(folder: &Path, artifact: &Path, manifest: &mut Manifest) -> rumoca_bevy::Result<()> {
    manifest.sha256 = digest(&fs::read(artifact)?);
    let path = entry(folder, &manifest.scene);
    let dest = folder.join(format!("{}.rumsim", manifest.sha256));
    fs::rename(artifact, &dest)?;
    let mut file = tempfile::NamedTempFile::new_in(folder)?;
    serde_json::to_writer_pretty(&mut file, manifest)?;
    file.write_all(b"\n")?;
    file.persist(&path)?;
    println!(
        "{} / {} / {} -> {}",
        manifest.world,
        manifest.spawn,
        manifest.entity,
        path.display()
    );
    Ok(())
}

pub fn command(host: &Host, source: &str, scratch: &Path) -> io::Result<Command> {
    if let Some(dir) = &host.sessions {
        let manifest = entry(dir, source);
        if manifest.try_exists()? {
            let item: Manifest = serde_json::from_slice(&fs::read(manifest)?)?;
            if item.schema != 1
                || item.scene != source
                || item.sha256.len() != 64
                || !item.sha256.bytes().all(|b| b.is_ascii_hexdigit())
            {
                return Err(io::Error::other("Session does not match this placement"));
            }
            let image = dir.join(format!("{}.rumsim", item.sha256));
            if item.sha256 != digest(&fs::read(&image)?) {
                return Err(io::Error::other("Damaged session image"));
            }
            let mut solver = Command::new(&host.rumoca);
            solver.args(["sim", "serve"]).arg(image);
            return Ok(solver);
        }
    }
    let mut solver = source_command(host, source, scratch, false)?;
    solver.args(["--solver", "rk-like", "--t-end", "86400", "--serve-stdio"]);
    Ok(solver)
}
