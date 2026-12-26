use super::options::Host;
use bevy::prelude::*;
use rumoca_bevy::Result;
use serde::Deserialize;
use std::collections::BTreeMap;
use std::{
    fs,
    path::{Path, PathBuf},
};

#[derive(Clone, Deserialize, Default)]
#[serde(default, deny_unknown_fields)]
pub struct Rule {
    any: Vec<String>,
    all: Vec<String>,
    none: Vec<String>,
}

impl Rule {
    pub fn matches(&self, tags: &[String]) -> bool {
        !(self.any.is_empty() && self.all.is_empty() && self.none.is_empty())
            && (self.any.is_empty() || self.any.iter().any(|v| tags.contains(v)))
            && self.all.iter().all(|v| tags.contains(v))
            && !self.none.iter().any(|v| tags.contains(v))
    }
}

#[derive(Deserialize, Default)]
#[serde(default)]
pub struct Point {
    pub id: String,
    pub label: String,
    #[serde(rename = "positionENU")]
    pub position: [f32; 3],
    pub heading: Option<f32>,
    #[serde(rename = "orbitAngle")]
    pub orbit_angle: Option<f32>,
    #[serde(rename = "orbitTilt")]
    pub orbit_tilt: Option<f32>,
    #[serde(rename = "surfaceOffset")]
    pub surface_offset: f32,
    pub suggest: Vec<Rule>,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase", deny_unknown_fields)]
pub struct Preview {
    pub distance: Option<f32>,
    pub height: Option<f32>,
    pub lift: f32,
    pub ground_lift: Option<f32>,
    pub yaw: Option<f32>,
    pub wardrobe_scene: Option<usize>,
    pub z_up: bool,
    pub scale: Option<f32>,
    pub ground: String,
    pub water_height: Option<f32>,
    scene: Option<String>,
    asset: Option<String>,
    example_asset: Option<String>,
    sim_asset: Option<String>,
    sim_folder: Option<String>,
    tiles: Option<String>,
    layers: Vec<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Visualization {
    glb: Option<String>,
    links: Vec<String>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Camera {
    #[serde(flatten)]
    pub view: rumoca_bevy::CameraView,
    pub near: Option<f32>,
    #[serde(default)]
    pub show_body: bool,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub struct Item {
    pub cameras: Vec<Camera>,
    pub name: String,
    pub tags: Vec<String>,
    pub spawn_points: Vec<Point>,
    pub scenarios: BTreeMap<String, String>,
    pub session_model: Option<String>,
    placement_model: Option<String>,
    scenario_adapters: Option<Vec<String>>,
    #[serde(skip)]
    pub model: String,
    #[serde(skip)]
    pub adapters: Vec<String>,
    #[serde(skip)]
    pub bindings: BTreeMap<String, super::binding::Binding>,
    pub preview: Preview,
    visualization: Visualization,
    district_spawns: Option<Point>,
    spawns: Vec<Point>,
    #[serde(skip)]
    pub id: String,
    #[serde(skip)]
    pub panel: Option<rumoca_view::Panel>,
    #[serde(skip)]
    pub files: Vec<String>,
    #[serde(skip)]
    pub chart: Option<String>,
    #[serde(skip)]
    pub links: Vec<String>,
    #[serde(skip)]
    pub tiles: Vec<Tile>,
    #[serde(skip)]
    pub surfaces: crate::terrain::Surfaces,
    #[serde(skip)]
    pub rig: Option<super::rig::Setup>,
}

impl Item {
    pub fn on_board(&self) -> Option<&Camera> {
        self.cameras.iter().find(|camera| {
            let view = &camera.view;
            matches!(view.mode, rumoca_bevy::CameraMode::FirstPerson)
                && view.anchor == "root"
                && view.frame == "root"
        })
    }

    pub fn link_yaw(&self) -> f32 {
        if self.links.is_empty() {
            0.
        } else {
            self.preview.yaw.unwrap_or(super::live::GLB_FORWARD)
        }
    }
}

#[derive(Resource)]
pub struct Catalog {
    pub host: Host,
    pub worlds: Vec<Item>,
    pub entities: Vec<Item>,
}

fn stage(dir: &Path, source: &Path, item: &mut Item) -> Result<()> {
    if !source.is_file() {
        return Ok(());
    }
    let name = format!("{}-{}.glb", item.id, item.files.len());
    fs::write(
        dir.join(&name),
        crate::assets::native_glb(&fs::read(source)?)?,
    )?;
    item.files.push(name);
    Ok(())
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Tile {
    pub min_x: f32,
    pub min_z: f32,
    pub max_x: f32,
    pub max_z: f32,
    near: String,
    far: String,
    #[serde(default)]
    pub obstacles: Vec<[f64; 7]>,
    #[serde(skip)]
    source: PathBuf,
    #[serde(skip)]
    target: PathBuf,
}

impl Tile {
    pub fn distance(&self, east: f32, south: f32) -> f32 {
        let x = east.clamp(self.min_x, self.max_x);
        let z = south.clamp(self.min_z, self.max_z);
        (east - x).hypot(south - z)
    }

    pub fn stage(&self, near: bool) -> Result<String> {
        let path = Path::new(if near { &self.near } else { &self.far });
        let name = path.file_name().ok_or("Missing tile filename")?;
        let target = self.target.join(name);
        if !target.exists() {
            let data = crate::assets::native_glb(&fs::read(self.source.join(path))?)?;
            fs::write(target, data)?;
        }
        Ok(name.to_string_lossy().into_owned())
    }
}

#[derive(Deserialize)]
struct RoadSpawn {
    id: String,
    label: String,
    east: f32,
    north: f32,
    up: f32,
    heading: f32,
}
#[derive(Deserialize)]
struct District {
    tiles: Vec<Tile>,
    #[serde(default)]
    spawns: Vec<RoadSpawn>,
}

fn read_district(dir: &Path, source: &Path, item: &mut Item) -> Result<()> {
    let Some(index) = &item.preview.tiles else {
        return Ok(());
    };
    let path = source.join(index);
    if !path.is_file() && item.preview.sim_folder.is_some() {
        return Ok(());
    }
    let district: District = serde_json::from_slice(&fs::read(path)?)?;
    if let Some(defaults) = item.district_spawns.take() {
        item.spawn_points = district
            .spawns
            .into_iter()
            .map(|s| Point {
                surface_offset: item
                    .spawns
                    .iter()
                    .find(|p| p.id == s.id)
                    .unwrap_or(&defaults)
                    .surface_offset,
                id: s.id,
                label: s.label,
                position: [s.east, s.north, s.up],
                heading: Some(s.heading),
                orbit_angle: defaults.orbit_angle,
                orbit_tilt: defaults.orbit_tilt,
                suggest: defaults.suggest.clone(),
            })
            .collect();
    }
    for entry in fs::read_dir(source)? {
        let path = entry?.path();
        if matches!(
            path.extension().and_then(|s| s.to_str()),
            Some("jpg" | "png" | "jpeg")
        ) {
            fs::copy(&path, dir.join(path.file_name().unwrap()))?;
        }
    }
    item.tiles = district.tiles;
    for tile in &mut item.tiles {
        tile.source = source.to_owned();
        tile.target = dir.to_owned();
    }
    Ok(())
}

fn qualify_models(item: &mut Item, package: &str, path: &Path) -> Result<()> {
    let base = format!("{package}.{}", item.id);
    let class = item.placement_model.as_deref().unwrap_or("World");
    if package.ends_with(".Worlds") && !path.join(format!("{class}.mo")).is_file() {
        return Err(format!("Unknown placement model {base}.{class}").into());
    }
    item.model = format!("{base}.{class}");
    item.adapters = item.scenario_adapters.take().unwrap_or_else(|| {
        if path.join("System.mo").is_file() {
            vec!["System".into()]
        } else {
            Vec::new()
        }
    });
    for class in item
        .scenarios
        .values_mut()
        .chain(&mut item.adapters)
        .chain(&mut item.session_model)
    {
        let source = path.join(format!("{class}.mo"));
        if !source.is_file() {
            return Err(format!("Unknown scenario {}", source.display()).into());
        }
        *class = format!("{base}.{class}");
    }
    Ok(())
}

fn read_item(host: &Host, path: &Path, dir: &Path, package: &str) -> Result<Item> {
    let root = &host.root;
    let mut item: Item = serde_json::from_slice(&fs::read(path.join("model.json"))?)?;
    item.id = path.file_name().unwrap().to_string_lossy().into_owned();
    if item.id == "AgibotA3Ultra"
        && let Some(root) = &host.agibot
    {
        item.rig = Some(super::rig::Setup {
            preview: root.into(),
            presentation: path.join("Resources/presentation.json"),
            executable: host.agibot_runner.clone(),
            timings: false,
        });
    }
    if item.name.is_empty() {
        item.name = item.id.clone()
    }
    if path.join("Controls.mo").is_file() {
        item.panel = Some(super::controls::read(&item.id)?);
    }
    item.links = std::mem::take(&mut item.visualization.links);
    qualify_models(&mut item, package, path)?;
    let assets = host
        .assets
        .clone()
        .unwrap_or_else(|| root.join("packages/sim/viewer/assets"));
    let sim = assets.parent().ok_or("Missing simulator root")?;
    let visuals = item
        .preview
        .sim_folder
        .as_ref()
        .map(|p| sim.join(p))
        .unwrap_or_else(|| path.join("Resources/Visualization"));
    if let Some(layer) = rumoca_view::chart::layer(&item.model) {
        let source = visuals.join(layer.file);
        if source.is_file() {
            let file = format!("{}-{}", item.id, layer.file);
            fs::copy(source, dir.join(&file))?;
            item.chart = Some(file);
        }
    }
    let manifest = visuals.join("manifest.json");
    if manifest.is_file() {
        item.surfaces = serde_json::from_slice(&fs::read(manifest)?)?;
    }
    let scene = item
        .preview
        .scene
        .as_ref()
        .or(item.visualization.glb.as_ref())
        .cloned()
        .unwrap_or_else(|| format!("{}.glb", item.id));
    stage(dir, &visuals.join(scene), &mut item)?;
    for file in item.preview.layers.clone() {
        stage(dir, &visuals.join(file), &mut item)?;
    }
    for candidate in [
        item.preview
            .example_asset
            .as_ref()
            .map(|file| root.join("examples/assets/models").join(file)),
        item.preview.asset.as_ref().map(|file| assets.join(file)),
        item.preview.sim_asset.as_ref().map(|file| sim.join(file)),
    ]
    .into_iter()
    .flatten()
    {
        stage(dir, &candidate, &mut item)?;
    }
    read_district(dir, &visuals, &mut item)?;
    if item.spawn_points.is_empty() {
        item.spawn_points.push(Point {
            id: "origin".into(),
            label: "Origin".into(),
            ..default()
        })
    }
    Ok(item)
}

fn read_items(host: &Host, kind: &str, dir: &Path) -> Result<Vec<Item>> {
    let mut entries = Vec::new();
    for pack in ["RumPakStd", "RumPakCities"] {
        let library = host.root.join("modelica/packs").join(pack).join(kind);
        if !library.is_dir() {
            continue;
        }
        for entry in fs::read_dir(library)? {
            let path = entry?.path();
            if path.join("model.json").is_file() && path.join("package.mo").is_file() {
                let item = read_item(host, &path, dir, &format!("{pack}.{kind}"))
                    .map_err(|e| format!("{}: {e}", path.display()))?;
                entries.push(item);
            }
        }
    }
    entries.sort_by_key(|i| (i.id != "Empty", i.name.to_lowercase()));
    Ok(entries)
}

impl Catalog {
    pub fn override_city(
        &mut self,
        dir: &Path,
        visuals: &Path,
        rig: super::rig::Setup,
    ) -> Result<()> {
        #[derive(Deserialize)]
        struct WorldManifest {
            scene: String,
            #[serde(flatten)]
            surfaces: crate::terrain::Surfaces,
        }
        let manifest: WorldManifest =
            serde_json::from_slice(&fs::read(visuals.join("manifest.json"))?)?;
        let index = super::index(&self.worlds, "City")?;
        let world = &mut self.worlds[index];
        world.files.clear();
        world.surfaces = manifest.surfaces;
        let source = visuals.join(manifest.scene);
        if !source.is_file() {
            return Err(format!("Missing {}", source.display()).into());
        }
        stage(dir, &source, world)?;
        let entity = super::index(&self.entities, "AgibotA3Ultra")?;
        self.entities[entity].rig = Some(rig);
        Ok(())
    }

    pub fn load(host: &Host, dir: &Path) -> Result<Self> {
        let mut worlds = read_items(host, "Worlds", dir)?;
        let mut entities = read_items(host, "Entities", dir)?;
        super::binding::load(&host.root, &mut worlds, &entities)?;
        entities.insert(
            0,
            Item {
                id: "none".into(),
                name: "None".into(),
                ..default()
            },
        );
        Ok(Self {
            host: host.clone(),
            worlds,
            entities,
        })
    }
}
