//! A prepared session is a trusted build of one exact placement, never a mutable checkpoint.
#[cfg(test)]
mod tests;

use super::{
    Catalog, Picker,
    binding::Binding,
    catalog::{Item, Point},
    fidelity::Fidelity,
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

#[derive(Clone, Default, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub(super) struct Manifest {
    schema: u32,
    world: String,
    entity: String,
    spawn: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    fidelity: Option<super::fidelity::Label>,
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

#[derive(Deserialize)]
struct Index {
    version: String,
    placements: Vec<Indexed>,
}

#[derive(Deserialize)]
struct Indexed {
    bytes: u64,
    #[serde(rename = "browser")]
    _browser: Option<serde::de::IgnoredAny>,
    #[serde(flatten)]
    manifest: Manifest,
}

fn hex(value: &str, length: usize) -> bool {
    value.len() == length
        && value
            .bytes()
            .all(|b| b.is_ascii_hexdigit() && !b.is_ascii_uppercase())
}

fn digest(contents: &[u8]) -> String {
    format!("{:x}", Sha256::digest(contents))
}

fn solver_command(path: &Path) -> Command {
    let command = Command::new(path);
    #[cfg(target_os = "linux")]
    let command = {
        let mut solver = command;
        // Compiling many short-lived kernels can stall in synchronous
        // huge-page compaction on a fragmented host. Keep this preference
        // local to the simulation process and respect allocator overrides.
        if std::env::var_os("MIMALLOC_ALLOW_THP").is_none()
            && std::env::var_os("mimalloc_allow_thp").is_none()
        {
            solver.env("MIMALLOC_ALLOW_THP", "0");
        }
        solver
    };
    command
}

fn source_command(host: &Host, source: &str, folder: &Path, prepare: bool) -> io::Result<Command> {
    let path = folder.join("PlacementScene.mo");
    fs::write(&path, source)?;
    let mut solver = solver_command(&host.rumoca);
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

impl Manifest {
    fn new(
        world: &Item,
        point: &Point,
        item: &Item,
        binding: &Binding,
        fidelity: Option<&Fidelity>,
    ) -> io::Result<Self> {
        Ok(Self {
            schema: 1,
            world: world.model.clone(),
            entity: item.id.clone(),
            spawn: point.id.clone(),
            fidelity: fidelity.map(Fidelity::label),
            position_enu: point.position,
            heading: point.compass(),
            preset: matches!(binding, Binding::Preset { .. }),
            links: item.links.clone(),
            has_controls: binding.has_controls(item),
            _legacy_panel: None,
            scene: point.scene(binding)?,
            sha256: String::new(),
        })
    }

    pub(super) fn for_launch(
        c: &Catalog,
        p: &Picker,
        point: &Point,
        binding: &Binding,
        fidelity: Option<&Fidelity>,
    ) -> io::Result<Self> {
        Self::new(
            &c.worlds[p.world],
            point,
            &c.entities[p.entity],
            binding,
            fidelity,
        )
    }

    fn key(&self) -> (&str, &str, &str, Option<&str>) {
        (
            &self.world,
            &self.entity,
            &self.spawn,
            self.fidelity.as_ref().map(|f| f.id.as_str()),
        )
    }

    fn entry(&self, folder: &Path) -> io::Result<PathBuf> {
        // The browser packer verifies this same compact JSON tuple.
        let (world, entity, spawn, fidelity) = self.key();
        let identity = serde_json::to_vec(&(world, entity, spawn, fidelity, &self.scene))?;
        let path = folder.join(format!("{}.json", digest(&identity)));
        let legacy = folder.join(format!("{}.json", digest(self.scene.as_bytes())));
        // Reuse a scene-only filename on rebuild only for its original placement.
        if !path.try_exists()? && legacy.try_exists()? {
            let previous: Self = serde_json::from_slice(&fs::read(&legacy)?)?;
            if previous.key() == self.key() {
                return Ok(legacy);
            }
        }
        Ok(path)
    }

    pub(super) fn matches(&self, other: &Self) -> bool {
        self.key() == other.key()
            && self.scene == other.scene
            && self.links == other.links
            && self.preset == other.preset
            && self.heading == other.heading
            && self.position_enu == other.position_enu
    }
}

fn selected(world: &Item, point: &Point, item: &Item) -> rumoca_lab_bevy::Result<Vec<Manifest>> {
    let binding = world
        .bindings
        .get(&item.id)
        .ok_or("No Modelica adapter for this placement")?;
    if let Binding::Missing(services) = binding {
        return Err(format!("Missing {}", services.join(", ")).into());
    }
    let make = |binding: &Binding, fidelity| Manifest::new(world, point, item, binding, fidelity);
    let mut scenes = vec![make(binding, None)?];
    for choice in world.alternatives(item, point) {
        scenes.push(make(&choice.binding(binding), Some(choice))?);
    }
    Ok(scenes)
}

pub fn prepare(catalog: &Catalog, picker: &Picker, folder: &Path) -> rumoca_lab_bevy::Result<()> {
    let world = &catalog.worlds[picker.world];
    let point = &world.spawn_points[picker.point];
    let item = &catalog.entities[picker.entity];
    let mut scenes = selected(world, point, item)?;
    fs::create_dir_all(folder)?;
    build(&catalog.host, folder, &mut scenes)
}

pub(super) fn catalog_sessions(
    catalog: &Catalog,
    placements: &[Placement],
    folder: &Path,
) -> rumoca_lab_bevy::Result<()> {
    let mut scenes = Vec::new();
    for p in placements {
        let world = &catalog.worlds[p.world];
        let item = &catalog.entities[p.entity];
        match world.bindings.get(&item.id) {
            Some(Binding::Missing(_)) | None => continue,
            Some(_) => scenes.extend(selected(world, &world.spawn_points[p.point], item)?),
        }
    }
    validate_placements(&scenes)?;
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

fn validate_placements(scenes: &[Manifest]) -> rumoca_lab_bevy::Result<()> {
    if scenes.is_empty() {
        return Err("No compatible Modelica sessions selected".into());
    }
    let mut keys = std::collections::BTreeSet::new();
    for m in scenes {
        if !keys.insert(m.key()) {
            return Err(format!(
                "Duplicate session placement {}/{}/{}",
                m.world, m.spawn, m.entity
            )
            .into());
        }
    }
    Ok(())
}

fn build(host: &Host, folder: &Path, group: &mut [Manifest]) -> rumoca_lab_bevy::Result<()> {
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

fn publish(folder: &Path, artifact: &Path, manifest: &mut Manifest) -> rumoca_lab_bevy::Result<()> {
    manifest.sha256 = digest(&fs::read(artifact)?);
    let path = manifest.entry(folder)?;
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

/// Keep a source-built image alive until the last process using that placement exits.
pub(super) struct Image {
    path: PathBuf,
    digest: String,
    length: Option<u64>,
    _owner: Option<tempfile::TempDir>,
}

impl Image {
    fn installed(host: &Host, target: &Manifest) -> io::Result<Option<Self>> {
        let Some(dir) = &host.sessions else {
            return Ok(None);
        };
        let manifest = target.entry(dir)?;
        let index = dir.join("index.json");
        let (item, length) = if manifest.try_exists()? {
            (
                serde_json::from_slice::<Manifest>(&fs::read(manifest)?)?,
                None,
            )
        } else if index.try_exists()? {
            let catalog: Index = serde_json::from_slice(&fs::read(index)?)?;
            if !hex(&catalog.version, 16) {
                return Err(io::Error::other("Invalid session index version"));
            }
            let mut entries = catalog
                .placements
                .into_iter()
                .filter(|p| p.manifest.key() == target.key());
            let Some(row) = entries.next() else {
                return Ok(None);
            };
            if entries.next().is_some() {
                return Err(io::Error::other("Duplicate session placement in index"));
            }
            (row.manifest, Some(row.bytes))
        } else {
            return Ok(None);
        };
        if item.schema != 1 || !item.matches(target) || !hex(&item.sha256, 64) {
            return Err(io::Error::other("Session does not match this placement"));
        }
        Ok(Some(Self {
            path: dir.join(format!("{}.rumsim", item.sha256)),
            digest: item.sha256,
            length,
            _owner: None,
        }))
    }

    /// The optional planning pass consumes the same artifact as the solver.
    pub(super) fn for_plan(host: &Host, target: &Manifest) -> io::Result<Self> {
        if let Some(image) = Self::installed(host, target)? {
            return Ok(image);
        }
        let scratch = tempfile::tempdir()?;
        let path = scratch.path().join("PlacementScene.rumsim");
        let status = source_command(host, &target.scene, scratch.path(), true)?
            .arg("--output")
            .arg(&path)
            .status()?;
        if !status.success() {
            return Err(io::Error::other(format!(
                "Cannot prepare placement ({status})"
            )));
        }
        let digest = digest(&fs::read(&path)?);
        Ok(Self {
            path,
            digest,
            length: None,
            _owner: Some(scratch),
        })
    }

    pub(super) fn bytes(&self) -> io::Result<Vec<u8>> {
        let bytes = fs::read(&self.path)?;
        if self
            .length
            .is_some_and(|length| length != bytes.len() as u64)
            || self.digest != digest(&bytes)
        {
            return Err(io::Error::other("Damaged session image"));
        }
        Ok(bytes)
    }

    fn command(&self, host: &Host) -> io::Result<Command> {
        self.bytes()?;
        let mut solver = solver_command(&host.rumoca);
        solver.args(["sim", "serve"]).arg(&self.path);
        Ok(solver)
    }
}

pub fn command(
    host: &Host,
    target: &Manifest,
    scratch: &Path,
    binding: &Binding,
    planned: Option<&Image>,
) -> io::Result<Command> {
    if let Some(image) = planned {
        return image.command(host);
    }
    if let Some(image) = Image::installed(host, target)? {
        return image.command(host);
    }
    let mut solver = source_command(host, &target.scene, scratch, false)?;
    if binding.rk4_step().is_none() {
        solver.args(["--solver", "rk-like"]);
    }
    solver.args(["--t-end", "86400", "--serve-stdio"]);
    Ok(solver)
}
