//! Bind surveyed street routes to the same clock, daylight and actor joints as the web host.
pub(in crate::launch) mod clock;
mod pedestrian;

use super::{Catalog, Content, Picker, Screen, SimulationCamera};
use bevy::{
    gltf::{GltfMaterial, GltfMaterialName},
    prelude::*,
};
pub(in crate::launch) use pedestrian::bind;
use rumoca_lab_bevy::{Result, earth::EarthView, renderer::ParkedDetail};
use serde::Deserialize;
use std::path::Path;

camera!(
    street_progress,
    f64,
    [seconds, speed, offset, length, sunUp, night, day, threshold],
    [station, active, travel]
);
camera!(
    street_pose,
    f64,
    [
        station, travel, speed, walk, eyeX, eyeY, eyeZ, e0, n0, u0, s0, e1, n1, u1, s1, travel0,
        travel1, prevE, prevN, prevU, prevS, nextE, nextN, nextU, nextS, length, seed
    ],
    [
        x, y, z, qx, qy, qz, qw, phase, walking, visible, odometer, width, height, depth
    ]
);
camera!(
    vehicle_actor,
    f64,
    [id, eyeX, eyeY, eyeZ, x, y, z, travel, sunUp],
    [style, level, roll, lights]
);

#[derive(Deserialize)]
struct Route {
    id: u32,
    walk: bool,
    speed: f64,
    offset: f64,
    activity: [f64; 2],
    threshold: f64,
    points: Vec<[f64; 4]>,
    #[serde(default, rename = "wheelTravel")]
    wheel_travel: Vec<f64>,
}

impl Route {
    fn pose(&self, eye: Vec3, time: f64, sun: f64) -> Option<(Transform, [f64; 2], f64)> {
        if self.points.len() < 2 {
            return None;
        }
        let p = street_progress::project(
            time,
            self.speed,
            self.offset,
            self.points.last()?[3],
            sun,
            self.activity[0],
            self.activity[1],
            self.threshold,
        );
        if p.active <= 0. {
            return None;
        }
        let next = self
            .points
            .partition_point(|v| v[3] <= p.station)
            .clamp(1, self.points.len() - 1);
        let [e0, n0, u0, s0] = self.points[next - 1];
        let [e1, n1, u1, s1] = self.points[next];
        let end = self.points.len() - 1;
        let [pe, pn, pu, ps] = self.points[if next == 1 { end - 1 } else { next - 2 }];
        let [ne, nn, nu, ns] = self.points[if next == end { 1 } else { next + 1 }];
        let v = street_pose::project(
            p.station,
            p.travel,
            self.speed,
            f64::from(self.walk),
            eye.x.into(),
            eye.y.into(),
            eye.z.into(),
            e0,
            n0,
            u0,
            s0,
            e1,
            n1,
            u1,
            s1,
            self.wheel_travel.get(next - 1).copied().unwrap_or(s0),
            self.wheel_travel.get(next).copied().unwrap_or(s1),
            pe,
            pn,
            pu,
            ps,
            ne,
            nn,
            nu,
            ns,
            self.points[end][3],
            self.id.into(),
        );
        let pose = Transform::from_xyz(v.x as f32, v.y as f32, v.z as f32)
            .with_rotation(Quat::from_xyzw(
                v.qx as f32,
                v.qy as f32,
                v.qz as f32,
                v.qw as f32,
            ))
            .with_scale(Vec3::new(v.width as f32, v.height as f32, v.depth as f32));
        (v.visible > 0.).then_some((pose, [v.phase, v.walking], v.odometer))
    }
}

#[derive(Deserialize)]
pub(in crate::launch) struct Activity {
    routes: Vec<Route>,
    #[serde(skip)]
    indexed: bool,
    #[serde(skip)]
    person: String,
    #[serde(skip)]
    vehicle: String,
}

impl Activity {
    pub(in crate::launch) fn read(
        root: &Path,
        visuals: &Path,
        routes: &[u8],
        actors: Option<&[String]>,
        mut register: impl FnMut(&Path, &str) -> Result<String>,
    ) -> Result<Self> {
        let mut data: Self = serde_json::from_slice(routes)?;
        let mut models = Vec::new();
        if data.routes.iter().any(|r| r.walk) {
            let person = root
                .join("modelica/packs/RumPakStd/Entities/Actor/Resources/Visualization/Momentum");
            models.push(("Person.glb", person, &mut data.person));
        }
        if data.routes.iter().any(|r| !r.walk) {
            models.push(("vehicle.glb", visuals.to_owned(), &mut data.vehicle));
        }
        if let Some(names) = actors
            && names
                .iter()
                .map(String::as_str)
                .ne(models.iter().map(|m| m.0))
        {
            return Err("Terrain actors do not match activity routes".into());
        }
        for (name, dir, key) in models {
            *key = register(&dir, name)?;
        }
        data.indexed = actors.is_some();
        Ok(data)
    }

    fn shareable(&self) -> bool {
        self.indexed && !self.routes.is_empty()
    }
}

struct Instance {
    root: Entity,
    scene: usize,
    wheels: Option<Vec<Entity>>,
}

impl vehicle_actor::Output {
    fn at(id: u32, eye: Vec3, position: Vec3, travel: f64, sun: f64) -> Self {
        let [ex, ey, ez] = eye.as_dvec3().to_array();
        let [x, y, z] = position.as_dvec3().to_array();
        vehicle_actor::project(id.into(), ex, ey, ez, x, y, z, travel, sun)
    }

    fn scene(&self) -> usize {
        // The source scene groups all variants for browser loaders.
        1 + 3 * self.style as usize + self.level as usize
    }
}

fn parked_level(eye: Vec3, position: Vec3) -> u8 {
    vehicle_actor::Output::at(0, eye, position, 0., 0.).level as u8
}

pub(in crate::launch) fn parked_detail(
    view: Res<EarthView>,
    mut cars: Query<(Ref<ParkedDetail>, &ChildOf, &mut Visibility)>,
    mut last_eye: Local<Option<Vec3>>,
    roots: Query<&Transform>,
) {
    let eye = view.frame[0].truncate();
    let moved = last_eye.replace(eye) != Some(eye);
    for (parked, parent, mut visible) in &mut cars {
        if !moved && !parked.is_added() {
            continue;
        }
        let Ok(root) = roots.get(parent.parent()) else {
            continue;
        };
        visible.set_if_neq(if parked.0 == parked_level(eye, root.translation) {
            Visibility::Inherited
        } else {
            Visibility::Hidden
        });
    }
}

impl Instance {
    fn drive(
        &mut self,
        (v, scene): (vehicle_actor::Output, &Handle<WorldAsset>),
        commands: &mut Commands,
        children: &Query<&Children>,
        names: &Query<&Name>,
        objects: &mut Query<(&mut Transform, &mut Visibility), Without<SimulationCamera>>,
    ) {
        if self.scene != v.scene() {
            commands
                .entity(self.root)
                .insert(WorldAssetRoot(scene.clone()));
            self.scene = v.scene();
            self.wheels = None;
            return;
        }
        if children.get(self.root).is_err() {
            return;
        }
        let wheels = self.wheels.get_or_insert_with(|| {
            children
                .iter_descendants(self.root)
                .filter(|id| {
                    names
                        .get(*id)
                        .is_ok_and(|n| n.as_str().starts_with("Wheel"))
                })
                .collect()
        });
        let roll = Quat::from_rotation_x(v.roll as f32);
        for &wheel in wheels.iter() {
            if let Ok((mut t, _)) = objects.get_mut(wheel)
                && t.rotation != roll
            {
                t.rotation = roll;
            }
        }
    }
}

struct Lens {
    source: Handle<GltfMaterial>,
    surface: Handle<StandardMaterial>,
}

impl Lens {
    // All nine variants share the same materials. Read the source world once
    // before raster mode replaces the live meshes' standard material handles.
    fn bind(gltf: &Gltf, scenes: &Assets<WorldAsset>) -> Option<Vec<Self>> {
        let world = &scenes.get(gltf.scenes.first()?)?.world;
        let mut lenses =
            world.try_query::<(&GltfMaterialName, &MeshMaterial3d<StandardMaterial>)>()?;
        Some(
            ["Running lights", "Tail lights"]
                .into_iter()
                .filter_map(|name| {
                    let source = gltf.named_materials.get(name)?.clone();
                    let (_, surface) = lenses.iter(world).find(|(tag, _)| tag.0 == name)?;
                    Some(Self {
                        source,
                        surface: surface.0.clone(),
                    })
                })
                .collect(),
        )
    }

    fn illuminate(
        &self,
        originals: &Assets<GltfMaterial>,
        materials: &mut Assets<StandardMaterial>,
        intensity: f32,
    ) {
        let Some(lamp) = originals.get(&self.source) else {
            return;
        };
        let color = lamp.emissive * intensity;
        if materials
            .get(&self.surface)
            .is_some_and(|m| m.emissive != color)
            && let Some(mut m) = materials.get_mut(&self.surface)
        {
            m.emissive = color;
        }
    }
}

#[derive(Default)]
pub(in crate::launch) struct Groups {
    site: Option<(usize, usize)>,
    instances: Vec<Option<Instance>>,
    fleet: Option<Handle<Gltf>>,
    lenses: Option<Vec<Lens>>,
}

pub(in crate::launch) fn update(
    mut commands: Commands,
    picker: Res<Picker>,
    catalog: Res<Catalog>,
    clock: Res<clock::Clock>,
    server: Res<AssetServer>,
    models: Res<Assets<Gltf>>,
    scenes: Res<Assets<WorldAsset>>,
    originals: Res<Assets<GltfMaterial>>,
    camera: Single<&Transform, With<SimulationCamera>>,
    mut groups: Local<Groups>,
    mut walkers: Query<&mut pedestrian::Walker>,
    mut materials: ResMut<Assets<StandardMaterial>>,
    children: Query<&Children>,
    names: Query<&Name>,
    mut objects: Query<(&mut Transform, &mut Visibility), Without<SimulationCamera>>,
) {
    // Content roots retire in view::spawn when the point, world or screen changes.
    let site = (picker.screen == Screen::Running).then_some((picker.world, picker.point));
    if groups.site != site {
        groups.instances.clear();
        groups.fleet = None;
        groups.lenses = None;
        groups.site = site;
    }
    let Some((world, _)) = site else { return };
    let Some(data) = &catalog.worlds[world].activity else {
        return;
    };
    groups.instances.resize_with(data.routes.len(), || None);
    let Some((seconds, daylight)) = clock.sample else {
        for instance in groups.instances.iter().flatten() {
            if let Ok((_, mut visibility)) = objects.get_mut(instance.root) {
                visibility.set_if_neq(Visibility::Hidden);
            }
        }
        return;
    };
    let fleet = if data.vehicle.is_empty() {
        None
    } else {
        let model = groups
            .fleet
            .get_or_insert_with(|| server.load(data.vehicle.clone()));
        models.get(&*model)
    };
    let mut lights = None;
    for (slot, route) in groups.instances.iter_mut().zip(&data.routes) {
        let Some((pose, stride, travel)) = route.pose(camera.translation, seconds, daylight) else {
            if let Some(instance) = slot
                && let Ok((_, mut visibility)) = objects.get_mut(instance.root)
            {
                visibility.set_if_neq(Visibility::Hidden);
            }
            continue;
        };
        let mut actor = None;
        if !route.walk {
            let Some(fleet) = fleet else { continue };
            let v = vehicle_actor::Output::at(
                route.id,
                camera.translation,
                pose.translation,
                travel,
                daylight,
            );
            let Some(scene) = fleet.scenes.get(v.scene()).or_else(|| fleet.scenes.first()) else {
                continue;
            };
            lights = Some(v.lights as f32);
            actor = Some((v, scene));
        }
        let instance = slot.get_or_insert_with(|| {
            let model = actor.as_ref().map_or_else(
                || server.load(GltfAssetLabel::Scene(0).from_asset(data.person.clone())),
                |(_, scene)| (*scene).clone(),
            );
            let root = commands
                .spawn((
                    Content,
                    Name::new(format!("Route {}", route.id)),
                    WorldAssetRoot(model),
                    pose,
                    Visibility::Inherited,
                ))
                .id();
            if route.walk {
                commands
                    .entity(root)
                    .insert(pedestrian::Walker::new(route.id, stride));
            }
            Instance {
                root,
                scene: actor.as_ref().map_or(0, |(v, _)| v.scene()),
                wheels: None,
            }
        });
        if let Ok((mut root, mut visibility)) = objects.get_mut(instance.root) {
            root.set_if_neq(pose);
            visibility.set_if_neq(Visibility::Inherited);
        }
        if let Some(car) = actor {
            instance.drive(car, &mut commands, &children, &names, &mut objects);
        } else if let Ok(mut walker) = walkers.get_mut(instance.root) {
            walker.update(stride, &mut objects);
        }
    }
    if let (Some(fleet), Some(lights)) = (fleet, lights) {
        if groups.lenses.is_none() {
            groups.lenses = Lens::bind(fleet, &scenes);
        }
        for lens in groups.lenses.iter().flatten() {
            lens.illuminate(&originals, &mut materials, lights);
        }
    }
}

#[test]
fn wheels_and_lenses_follow_travel_and_sunlight_across_levels() {
    let view = |eye, sun| vehicle_actor::Output::at(5, eye, Vec3::ZERO, 4., sun);
    let near = view(Vec3::ZERO, 1.);
    let mid = view(Vec3::X * 80., 0.06);
    let far = view(Vec3::Y * 200., -1.);
    assert_eq!([near.scene(), mid.scene(), far.scene()], [7, 8, 9]);
    assert_eq!([near.lights, mid.lights, far.lights], [0., 0.5, 1.]);
    assert!(near.roll < 0.);
    assert_eq!(near.roll, far.roll);
    assert_eq!(parked_level(Vec3::X * 80., Vec3::ZERO), mid.level as u8);
}

#[test]
fn routes_rewind_follow_grade_and_share_the_walker_gait() {
    let mut route = Route {
        id: 1,
        walk: true,
        speed: 1.,
        offset: 0.,
        threshold: 0.5,
        activity: [0., 1.],
        points: vec![[0., 0., 2., 0.], [10., 0., 3., 10.], [0., 0., 2., 20.]],
        wheel_travel: vec![],
    };
    let eye = Vec3::ZERO;
    assert!(route.pose(eye, 0.25, -1.).is_none());
    let (walker, stride, _) = route.pose(eye, 0.25, 1.).unwrap();
    // Shortest possible closed path reverses at its middle waypoint.
    assert!((walker.translation.x - 0.25609375).abs() < 1e-6);
    assert!((1.97..=2.04).contains(&walker.translation.y));
    assert!((walker.rotation * Vec3::Z).abs_diff_eq(Vec3::X, 1e-5));
    assert!(pedestrian::joint(3., stride).x * pedestrian::joint(9., stride).x < 0.);
    assert!(route.pose(Vec3::X * 350., 0.25, 1.).is_none());
    route.walk = false;
    let (car, _, travel) = route.pose(Vec3::X * 350., 20.25, 1.).unwrap();
    assert_eq!(travel, 0.25);
    assert!(
        car.translation
            .abs_diff_eq(Vec3::new(0.25609375, 2.0256094, 0.), 1e-6)
    );
    assert!((car.rotation * Vec3::NEG_Z).abs_diff_eq(Vec3::new(10., 1., 0.).normalize(), 1e-5));
    route.wheel_travel = vec![0., 7., 7.];
    let (returning, _, travel) = route.pose(eye, 12., 1.).unwrap();
    assert_eq!(travel, 7.);
    assert!((returning.translation.x - 9.28).abs() < 1e-6);
    assert!((returning.rotation * Vec3::NEG_Z).x < 0.);
}
