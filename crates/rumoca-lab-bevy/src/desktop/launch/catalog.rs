use super::options::Host;
use bevy::prelude::*;
use rumoca_lab_bevy::Result;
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
        let hits = |clause: &[String]| clause.iter().filter(|v| tags.contains(v)).count() as f64;
        rumoca_lab::placement::TagRule {
            anyCount: self.any.len() as f64,
            allCount: self.all.len() as f64,
            noneCount: self.none.len() as f64,
            anyHits: hits(&self.any),
            allHits: hits(&self.all),
            noneHits: hits(&self.none),
        }
        .project()
        .suggested
            > 0.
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
    #[serde(rename = "scenarioParameters")]
    pub scenario_parameters: BTreeMap<String, BTreeMap<String, f64>>,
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
    sim_folder: Option<String>,
    tiles: Option<String>,
    layers: Vec<String>,
}

impl Preview {
    pub(super) fn surface(&self) -> rumoca_lab::actions::SceneSurface {
        rumoca_lab::actions::scene_surface(&self.ground, self.water_height)
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Visualization {
    glb: Option<String>,
    links: Vec<String>,
    cables: Vec<[String; 3]>,
    #[serde(rename = "linkFrame")]
    link_frame: LinkFrame,
}

#[derive(Default, Deserialize)]
enum LinkFrame {
    #[default]
    Gltf,
    #[serde(rename = "FLU")]
    ForwardLeftUp,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Camera {
    #[serde(flatten)]
    pub view: rumoca_adapter_bevy::CameraView,
    pub near: Option<f32>,
    pub target: Option<String>,
    pub framing_height: Option<f32>,
    #[serde(default)]
    pub show_body: bool,
}

#[derive(Deserialize)]
pub struct Credit {
    pub text: String,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub struct Item {
    #[serde(deserialize_with = "super::sound::Bank::component")]
    pub match_radio: super::sound::Bank,
    pub match_audio: Vec<super::sound::Effect>,
    pub match_asset: Option<String>,
    pub damage_parts: Vec<super::combat::DamagePart>,
    pub traffic: Vec<rumoca_lab::traffic::formation::Traffic>,
    pub credits: Vec<Credit>,
    #[serde(skip)]
    pub audio_directory: PathBuf,
    #[serde(skip)]
    pub has_tower: bool,
    pub cameras: Vec<Camera>,
    pub name: String,
    pub tags: Vec<String>,
    pub library_only: bool,
    pub spawn_points: Vec<Point>,
    pub scenarios: BTreeMap<String, String>,
    pub fidelities: BTreeMap<String, Vec<super::fidelity::Fidelity>>,
    pub session_model: Option<String>,
    pub session_rk4_step: Option<f64>,
    pub session_fidelities: Vec<super::fidelity::Fidelity>,
    placement_model: Option<String>,
    entry: Option<String>,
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
    pub panel: Option<rumoca_lab::Panel>,
    #[serde(skip)]
    pub files: Vec<String>,
    #[serde(skip)]
    pub charts: Vec<(rumoca_lab::chart::ChartImage, String)>,
    #[serde(skip)]
    pub links: Vec<String>,
    #[serde(skip)]
    pub tiles: Vec<Tile>,
    #[serde(skip)]
    pub streaming: Streaming,
    #[serde(skip)]
    pub surfaces: crate::terrain::Surfaces,
    #[serde(skip)]
    pub rig: Option<super::rig::Setup>,
}

impl Item {
    pub(super) fn cables(&self) -> &[[String; 3]] {
        &self.visualization.cables
    }

    fn character(&self) -> bool {
        self.tags
            .iter()
            .any(|tag| tag == super::menu::placement::CHARACTER_TAG)
    }

    pub(super) fn opens_editor(&self) -> bool {
        rumoca_lab::placement::LaunchTarget {
            catalogOnly: 1.,
            hasEntity: (self.id != "none").into(),
            direct: 0.,
            character: self.character().into(),
            wardrobe: self.preview.wardrobe_scene.is_some().into(),
            studio: 1.,
            formation: 0.,
            seatPrepared: 0.,
        }
        .project()
        .editor
            > 0.
    }

    pub(super) fn camera_access(
        &self,
        camera: Option<&Camera>,
    ) -> rumoca_lab::placement::CameraAccess {
        let view = camera.map(|c| &c.view);
        rumoca_lab::placement::CameraAccess {
            hasEntity: (self.id != "none").into(),
            character: self.character().into(),
            firstPerson: view
                .is_some_and(|v| matches!(v.mode, rumoca_adapter_bevy::CameraMode::FirstPerson))
                .into(),
            rootFrame: view.is_some_and(|v| v.frame == "root").into(),
            rootAnchor: view.is_some_and(|v| v.anchor == "root").into(),
            worldAnchor: view.is_some_and(|v| v.anchor == "world").into(),
        }
    }

    pub(super) fn preferred_point(&self, entity: &Item, requested: Option<usize>) -> usize {
        let binding = self.bindings.get(&entity.id);
        // All sites of a bound native world can compile on demand. Keep the first tie.
        self.spawn_points
            .iter()
            .enumerate()
            .rev()
            .max_by_key(|(i, point)| {
                rumoca_lab::placement::LaunchChoice {
                    prepared: binding.is_some_and(|b| b.physics().is_some()).into(),
                    controls: binding.is_some_and(|b| b.has_controls(entity)).into(),
                    live: 0.,
                    suggested: point
                        .suggest
                        .iter()
                        .any(|rule| rule.matches(&entity.tags))
                        .into(),
                    requested: (requested == Some(*i)).into(),
                    traffic: 0.,
                }
                .project()
                .siteRank as u8
            })
            .map_or(0, |(i, _)| i)
    }

    pub fn link_yaw(&self) -> f32 {
        if self.links.is_empty() {
            0.
        } else {
            self.preview.yaw.unwrap_or(super::live::GLB_FORWARD)
        }
    }

    pub fn link_rotation(&self) -> Quat {
        let flu = matches!(self.visualization.link_frame, LinkFrame::ForwardLeftUp);
        let q = super::view::link_axis::project(f32::from(flu), self.link_yaw());
        Quat::from_xyzw(q.x, q.y, q.z, q.w)
    }
}

#[derive(Resource)]
pub struct Catalog {
    pub host: Host,
    pub worlds: Vec<Item>,
    pub entities: Vec<Item>,
}

fn stage(dir: &Path, source: &Path, item: &mut Item) -> Result<()> {
    let bytes = match crate::assets::scene_bytes(source) {
        Ok(bytes) => bytes,
        Err(err) if err.kind() == std::io::ErrorKind::NotFound => return Ok(()),
        Err(err) => return Err(err.into()),
    };
    let name = format!("{}-{}.glb", item.id, item.files.len());
    fs::write(dir.join(&name), crate::assets::native_glb(&bytes)?)?;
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
#[derive(Default, Deserialize)]
#[serde(default)]
pub struct Streaming {
    pub near: Option<f32>,
    pub far: Option<f32>,
    pub height: Option<f32>,
    pub frustum: bool,
}

#[derive(Deserialize)]
struct District {
    tiles: Vec<Tile>,
    #[serde(default)]
    streaming: Streaming,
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
                scenario_parameters: defaults.scenario_parameters.clone(),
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
    item.streaming = district.streaming;
    for tile in &mut item.tiles {
        tile.source = source.to_owned();
        tile.target = dir.to_owned();
    }
    Ok(())
}

fn qualify_models(item: &mut Item, package: &str, path: &Path) -> Result<()> {
    let base = format!("{package}.{}", item.id);
    let class = if package.ends_with(".Worlds") {
        item.placement_model.as_deref().unwrap_or("World")
    } else {
        item.entry.as_deref().unwrap_or(&item.id)
    };
    if package.ends_with(".Worlds") && !path.join(format!("{class}.mo")).is_file() {
        return Err(format!("Unknown placement model {base}.{class}").into());
    }
    item.model = format!("{base}.{class}");
    item.qualify_fidelities(&base, path)?;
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
        let panel = super::controls::read(&item.id)?;
        let library = path.parent().ok_or("Missing pack directory")?;
        for &set in panel.instances {
            super::instances::stage(library, dir, set)?;
        }
        item.panel = Some(panel);
    }
    item.audio_directory = path.join("Resources/Audio");
    item.has_tower =
        path.join("Tower.mo").is_file() && super::sound::Tower::available(&item.audio_directory);
    item.links = std::mem::take(&mut item.visualization.links);
    qualify_models(&mut item, package, path)?;
    let assets = host
        .assets
        .clone()
        .unwrap_or_else(|| root.join("packages/lab/viewer/assets"));
    let sim = assets.parent().ok_or("Missing simulator root")?;
    let visuals = item
        .preview
        .sim_folder
        .as_ref()
        .map(|p| sim.join(p))
        .unwrap_or_else(|| path.join("Resources/Visualization"));
    if let Some(layer) = rumoca_lab::chart::layer(&item.model) {
        for image in layer.images() {
            let bytes = match crate::assets::scene_bytes(&visuals.join(image.file)) {
                Ok(bytes) => bytes,
                Err(err) if err.kind() == std::io::ErrorKind::NotFound => continue,
                Err(err) => return Err(err.into()),
            };
            let file = format!("{}-{}", item.id, image.file);
            fs::write(dir.join(&file), bytes)?;
            item.charts.push((image, file));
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
    if let Some(asset) = item.match_asset.take() {
        if Path::new(&asset).file_name().and_then(|p| p.to_str()) != Some(asset.as_str()) {
            return Err("Invalid equipment asset".into());
        }
        let name = format!("{}-equipment.glb", item.id);
        fs::write(
            dir.join(&name),
            crate::assets::native_glb(&crate::assets::scene_bytes(&visuals.join(&asset))?)?,
        )?;
        item.match_asset = Some(name);
    }
    stage(dir, &visuals.join(scene), &mut item)?;
    for file in item.preview.layers.clone() {
        stage(dir, &visuals.join(file), &mut item)?;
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
                if super::menu::discoverable(kind, &item.tags, item.library_only) {
                    entries.push(item);
                }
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
                name: super::menu::placement::NONE.into(),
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

#[test]
fn launcher_lists_public_worlds_and_only_selectable_entity_packages() {
    use super::menu::discoverable;
    let player = [String::from("Controllable")];
    let game = [String::from("Controllable"), String::from("Game")];
    for kind in ["Worlds", "Systems", "Entities"] {
        assert_eq!(discoverable(kind, &[], false), kind != "Entities");
        assert!(!discoverable(kind, &game, false));
    }
    assert!(discoverable("Entities", &player, false));
    assert!(!discoverable("Entities", &player, true));
}

#[test]
fn walking_camera_uses_the_character_role_independently_of_wardrobe_assets() {
    let mut actor: Item = serde_json::from_str(include_str!(
        "../../../../../modelica/packs/RumPakStd/Entities/Actor/model.json"
    ))
    .unwrap();
    actor.id = "Walker".into();
    assert!(actor.opens_editor());
    actor.preview.wardrobe_scene = None;
    assert!(!actor.opens_editor());
    assert_eq!(actor.camera_access(None).project().walking, 1.);
    actor.id = "Actor".into();
    actor.tags = vec!["Controllable".into()];
    actor.preview.wardrobe_scene = Some(0);
    assert!(!actor.opens_editor());
    assert_eq!(actor.camera_access(None).project().walking, 0.);
    let free = Item {
        id: "none".into(),
        ..Item::default()
    };
    assert_eq!(free.camera_access(None).project().walking, 1.);
}

#[test]
fn catalog_suggestions_break_ties_without_overriding_an_explicit_site() {
    let spawn_points = serde_json::from_str(
        r#"[{"id":"beach","suggest":[{},{"none":["Boat"]}]},
            {"id":"launch","suggest":[{"any":["Boat","Diver"],"all":["Controllable"],"none":["Air"]}]},
            {"id":"harbor","suggest":[{"all":["Boat"]}]}]"#,
    ).unwrap();
    let world = Item {
        spawn_points,
        ..Item::default()
    };
    let mut boat = Item {
        tags: vec!["Boat".into(), "Controllable".into()],
        ..Item::default()
    };
    assert_eq!(world.preferred_point(&boat, None), 1);
    assert_eq!(world.preferred_point(&boat, Some(0)), 0);
    boat.tags.push("Air".into());
    assert_eq!(world.preferred_point(&boat, None), 2);
    assert_eq!(world.preferred_point(&Item::default(), None), 0);
}

#[test]
fn relocation_pins_the_choice_until_a_world_is_selected() {
    use super::{Action, Picker, options::Options};
    use clap::Parser;

    let catalog = Catalog {
        host: Options::try_parse_from(["rumoca-lab-bevy"]).unwrap().host,
        worlds: vec![Item {
            spawn_points: serde_json::from_str(
                r#"[{"id":"beach"},{"id":"launch","suggest":[{"any":["Boat"]}]}]"#,
            )
            .unwrap(),
            ..Item::default()
        }],
        entities: vec![Item {
            tags: vec!["Boat".into()],
            ..Item::default()
        }],
    };
    let mut picker = Picker::default();
    picker.apply(Action::Relocate(0), &catalog);
    picker.apply(Action::Entity(0), &catalog);
    assert_eq!(picker.point, 0);
    picker.apply(Action::World(0), &catalog);
    assert_eq!(picker.point, 1);
}
