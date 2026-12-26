use super::{Catalog, Picker, Screen, ui};
use bevy::{
    gltf::GltfAssetLabel,
    input::mouse::{AccumulatedMouseMotion, AccumulatedMouseScroll},
    prelude::*,
};
use rumoca_bevy::{
    ocean_water::OceanWaterMaterial,
    renderer::{RenderMode, SimulationCamera},
};

#[derive(Component)]
pub enum Water {
    Animated,
    RaySurface,
}

pub fn sync_water(mode: Res<RenderMode>, mut surfaces: Query<(&Water, &mut Visibility)>) {
    for (kind, mut visibility) in &mut surfaces {
        let show = matches!(kind, Water::RaySurface) == (*mode == RenderMode::Ray);
        visibility.set_if_neq(if show {
            Visibility::Inherited
        } else {
            Visibility::Hidden
        });
    }
}

#[derive(Component)]
pub struct Content;
#[derive(Component)]
pub struct Subject;
#[derive(Default, Resource)]
pub struct Look {
    pub yaw: f32,
    tilt: f32,
    distance: f32,
    height: f32,
    first: bool,
    pub attached: bool,
    preset: (u8, u32),
}

pub fn spawn(
    mut commands: Commands,
    s: Res<Picker>,
    c: Res<Catalog>,
    mut look: ResMut<Look>,
    mut previous: Local<Option<(Screen, usize, usize, usize)>>,
    old: Query<(Entity, Has<Subject>), With<Content>>,
    mut clear: ResMut<ClearColor>,
    server: Res<AssetServer>,
    mut meshes: ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<StandardMaterial>>,
    mut seas: ResMut<Assets<OceanWaterMaterial>>,
) {
    let key = (s.screen, s.world, s.point, s.entity);
    if *previous == Some(key) {
        return;
    }
    let same_world = previous
        .is_some_and(|(screen, w, p, _)| screen == s.screen && w == s.world && p == s.point);
    *previous = Some(key);
    commands.remove_resource::<super::rig::Mounted>();
    for (entity, subject) in &old {
        if !same_world || subject {
            commands.entity(entity).despawn();
        }
    }
    clear.0 = ui::BASE;
    let editor = s.screen == Screen::Editor;
    if !editor && s.screen != Screen::Running {
        return;
    }
    let w = &c.worlds[s.world];
    let item = &c.entities[s.entity];
    let point = &w.spawn_points[s.point];
    let [east, north, up] = point.position;
    let mut origin = Vec3::new(east, up, -north);
    let yaw = std::f32::consts::FRAC_PI_2 - point.compass();
    let preview = &item.preview;
    if editor {
        origin = Vec3::ZERO;
        clear.0 = Color::srgb_u8(31, 62, 72)
    } else {
        clear.0 = Color::srgb_u8(158, 196, 222);
        for file in w.files.iter().filter(|_| !same_world) {
            commands.spawn((
                Content,
                WorldAssetRoot(server.load(GltfAssetLabel::Scene(0).from_asset(file.clone()))),
            ));
        }
    }
    let water = !editor && (w.preview.ground == "water" || w.preview.water_height.is_some());
    if !same_world && (editor || water || (w.files.is_empty() && w.tiles.is_empty())) {
        let color = if editor {
            Color::srgb_u8(54, 88, 96)
        } else if water {
            Color::srgb_u8(30, 110, 140)
        } else {
            Color::srgb_u8(106, 118, 122)
        };
        let size = if water { 6000. } else { 1800. };
        let plane = Mesh3d(meshes.add(Plane3d::default().mesh().size(size, size)));
        let height = if water {
            w.preview.water_height.unwrap_or(0.)
        } else {
            0.
        };
        let transform = Transform::from_xyz(origin.x, height, origin.z);
        let mut surface = commands.spawn((
            Content,
            plane.clone(),
            MeshMaterial3d(materials.add(color)),
            transform,
        ));
        if water {
            surface.insert((Water::RaySurface, bevy::light::NotShadowCaster));
            let sunlight = Vec3::new(5., 8., 4.).normalize();
            commands.spawn((
                Content,
                Water::Animated,
                plane,
                transform,
                bevy::light::NotShadowCaster,
                MeshMaterial3d(seas.add(OceanWaterMaterial::new(sunlight, 1., 0.45, false))),
            ));
        } else if !editor {
            let line = meshes.add(Cuboid::new(200., 0.004, 0.014));
            let paint = materials.add(Color::srgb_u8(65, 83, 92));
            for i in -100..=100 {
                for angle in [0., std::f32::consts::FRAC_PI_2] {
                    let rot = Quat::from_rotation_y(angle);
                    commands.spawn((
                        Content,
                        Mesh3d(line.clone()),
                        MeshMaterial3d(paint.clone()),
                        Transform::from_translation(rot * Vec3::new(0., 0., i as f32))
                            .with_rotation(rot),
                    ));
                }
            }
        }
    }
    let actor = item.id == "Actor";
    *look = Look {
        distance: if editor {
            2.7
        } else {
            preview.distance.unwrap_or(9.)
        },
        height: preview.height.unwrap_or(0.7),
        tilt: if editor {
            0.06
        } else {
            point.orbit_tilt.unwrap_or(0.28)
        },
        yaw: if editor {
            -0.18
        } else if actor {
            yaw - std::f32::consts::FRAC_PI_2
        } else {
            yaw + std::f32::consts::FRAC_PI_2 + point.orbit_angle.unwrap_or(2.48)
        },
        first: false,
        attached: false,
        preset: (0, 0),
    };
    let afloat = water && up <= w.preview.water_height.unwrap_or(0.);
    let lift = if afloat {
        preview.lift
    } else {
        preview.ground_lift.unwrap_or(preview.lift)
    };
    origin.y += lift + point.surface_offset;
    let heading = yaw + item.link_yaw();

    let mut subject = commands.spawn((
        Content,
        Subject,
        super::live::LinkPoses::default(),
        Transform::from_translation(origin).with_rotation(Quat::from_rotation_y(if editor {
            -std::f32::consts::FRAC_PI_2
        } else {
            heading
        })),
        Visibility::Inherited,
    ));
    if let Some(rig) = &item.rig {
        let id = subject.id();
        let base = Transform::from_translation(origin).with_rotation(Quat::from_rotation_y(yaw));
        match rig.mount(
            &w.surfaces,
            base,
            id,
            &mut meshes,
            &mut materials,
            &mut commands,
        ) {
            Ok(()) => return,
            Err(e) => warn!("Cannot open the local rig, using the catalog model: {e}"),
        }
        subject = commands.entity(id);
    }
    attach_model(&mut subject, item, &server);
}
pub fn attach_model(
    subject: &mut EntityCommands,
    item: &super::catalog::Item,
    server: &AssetServer,
) {
    let rotation = if item.links.is_empty() {
        item.preview.yaw.unwrap_or_default()
    } else {
        0.
    };
    let scale = item.preview.scale.unwrap_or(1.);
    let mut rotation = Quat::from_rotation_y(rotation);
    if item.preview.z_up {
        rotation *= Quat::from_rotation_x(-std::f32::consts::FRAC_PI_2);
    }
    for file in &item.files {
        let scene = server.load(
            GltfAssetLabel::Scene(item.preview.wardrobe_scene.unwrap_or(0))
                .from_asset(file.clone()),
        );
        subject.with_child((
            WorldAssetRoot(scene),
            Transform::from_rotation(rotation).with_scale(Vec3::splat(scale)),
        ));
    }
}

pub fn wardrobe(
    s: Res<Picker>,
    c: Res<Catalog>,
    mut nodes: Query<(Ref<Name>, &mut Visibility, &Children)>,
    parts: Query<&MeshMaterial3d<StandardMaterial>>,
    mut materials: ResMut<Assets<StandardMaterial>>,
) {
    if c.entities[s.entity].id != "Actor" {
        return;
    }
    for (name, mut visible, children) in &mut nodes {
        if !s.is_changed() && !name.is_added() {
            continue;
        }
        let name = name.as_str();
        let hair = [
            "hair_short02",
            "hair_short04",
            "hair_long01",
            "hair_ponytail01",
            "hair_bob01",
            "hair_afro01",
            "",
        ][s.hair];
        let clothing = ["clothing_tshirt", "clothing_hoodie"].contains(&name);
        if name.starts_with("hair_") || clothing {
            let show = name == hair || name == ["clothing_tshirt", "clothing_hoodie"][s.shirt];
            *visible = if show {
                Visibility::Inherited
            } else {
                Visibility::Hidden
            };
        }
        let rgb = if clothing {
            [
                [25, 128, 125],
                [195, 124, 37],
                [140, 42, 65],
                [68, 85, 111],
                [99, 107, 53],
            ][s.color]
        } else if name == "Body" {
            [[186, 125, 88], [99, 60, 46], [230, 181, 148]][s.skin]
        } else {
            continue;
        };
        for child in children.iter() {
            if let Ok(handle) = parts.get(child)
                && let Some(mut m) = materials.get_mut(&handle.0)
            {
                m.base_color = Color::srgb_u8(rgb[0], rgb[1], rgb[2]);
            }
        }
    }
}
pub fn navigate(
    s: Res<Picker>,
    catalog: Res<Catalog>,
    mut look: ResMut<Look>,
    keys: Res<ButtonInput<KeyCode>>,
    time: Res<Time>,
    mouse: Res<ButtonInput<MouseButton>>,
    pad: Res<super::pad::Pad>,
    motion: Res<AccumulatedMouseMotion>,
    wheel: Res<AccumulatedMouseScroll>,
    mut subjects: Query<(&mut Transform, &mut Visibility), With<Subject>>,
    mut camera: Single<&mut Transform, (With<Camera3d>, Without<Subject>)>,
) {
    let Ok((mut pose, mut visible)) = subjects.single_mut() else {
        return;
    };
    let editor = s.screen == Screen::Editor;
    let entity = &catalog.entities[s.entity];
    let preset = (s.overlay.view, s.overlay.camera_reset);
    if !editor && look.preset != preset {
        let point = &catalog.worlds[s.world].spawn_points[s.point];
        let back = -super::live::forward(&pose, entity.link_yaw());
        let yaw = back.x.atan2(back.z);
        let distance = entity.preview.distance.unwrap_or(9.);
        look.preset = preset;
        look.first = preset.0 == 1;
        look.attached = look.first && entity.on_board().is_some();
        (look.yaw, look.tilt, look.distance) = match preset.0 {
            1 if look.attached => (0., 0., distance),
            1 => (yaw + std::f32::consts::PI, 0.04, distance),
            2 => (yaw, 1.35, (distance * 5.).max(10.)),
            _ => (
                yaw + point
                    .orbit_angle
                    .unwrap_or(if entity.id == "Actor" { 0. } else { 2.48 }),
                point.orbit_tilt.unwrap_or(0.28),
                distance,
            ),
        };
    }
    if !pad.active() && mouse.pressed(MouseButton::Left) {
        look.yaw -= motion.delta.x * 0.008;
        look.tilt = (look.tilt + motion.delta.y * 0.006).clamp(-1.36, 1.54);
    }
    look.distance = (look.distance * (-wheel.delta.y * 0.12).exp()).clamp(
        (0.15 * entity.preview.distance.unwrap_or(9.)).clamp(0.035, 0.4),
        900.,
    );
    if !editor && !s.paused && entity.id == "none" {
        let axis = |a, b| i32::from(keys.pressed(a)) as f32 - i32::from(keys.pressed(b)) as f32;
        let dt = time.delta_secs().min(0.1);
        look.yaw += axis(KeyCode::KeyA, KeyCode::KeyD) * dt * 1.9;
        let camera_yaw = Quat::from_rotation_y(look.yaw);
        pose.rotation = camera_yaw;
        let walk = Vec3::new(
            axis(KeyCode::KeyE, KeyCode::KeyQ),
            0.,
            axis(KeyCode::KeyS, KeyCode::KeyW),
        )
        .clamp_length_max(1.);
        pose.translation += camera_yaw * walk * dt * 8.;
    }
    if look.attached
        && let Some(mount) = entity.on_board()
    {
        *visible = if mount.show_body {
            Visibility::Inherited
        } else {
            Visibility::Hidden
        };
        let mut root = *pose;
        root.rotation *= Quat::from_rotation_y(-entity.link_yaw());
        match mount.view.transform(root, root) {
            Ok(mut seat) => {
                seat.rotation *= Quat::from_euler(EulerRot::YXZ, look.yaw, -look.tilt, 0.);
                **camera = seat;
                return;
            }
            Err(error) => {
                warn!("Cannot use camera {}: {error}", mount.view.label);
                look.attached = false;
            }
        }
    }
    *visible = if look.first {
        Visibility::Hidden
    } else {
        Visibility::Inherited
    };
    let rot = Quat::from_rotation_y(look.yaw) * Quat::from_rotation_x(-look.tilt);
    let mut focus = pose.translation + Vec3::Y * look.height;
    if editor {
        focus -= rot * Vec3::X * 0.49;
    }
    let pos = if look.first {
        pose.translation
            + Vec3::Y
                * if entity.id == "Actor" || entity.id == "none" {
                    1.61
                } else {
                    look.height.max(0.07)
                }
    } else {
        focus + rot * Vec3::Z * look.distance
    };
    **camera = Transform::from_translation(pos).with_rotation(rot);
}

#[derive(Component)]
pub struct SceneryTile {
    index: usize,
    near: bool,
}

pub fn stream_tiles(
    mut commands: Commands,
    picker: Res<Picker>,
    catalog: Res<Catalog>,
    server: Res<AssetServer>,
    subject: Query<&Transform, With<Subject>>,
    active: Query<(Entity, &SceneryTile)>,
    mut projection: Single<&mut Projection, With<SimulationCamera>>,
    look: Res<Look>,
) {
    if let Projection::Perspective(ref mut perspective) = **projection {
        let seat = catalog
            .entities
            .get(picker.entity)
            .filter(|_| look.attached)
            .and_then(|item| item.on_board());
        perspective.fov = seat.map_or(std::f32::consts::FRAC_PI_4, |m| {
            m.view.fov_degrees.to_radians()
        });
        perspective.near = seat
            .and_then(|m| m.near)
            .unwrap_or_else(|| (look.distance * 0.05).clamp(0.002, 0.1));
    }
    let world = &catalog.worlds[picker.world];
    if picker.screen != Screen::Running || world.tiles.is_empty() {
        return;
    }
    let Ok(subject) = subject.single() else {
        return;
    };
    let center = subject.translation;
    let mut desired = std::collections::BTreeMap::new();
    for (index, tile) in world.tiles.iter().enumerate() {
        let distance = tile.distance(center.x, center.z);
        if distance < 1200. {
            desired.insert(index, (distance, distance < 460.));
        }
    }
    for (id, tile) in &active {
        if desired
            .get(&tile.index)
            .is_some_and(|(_, near)| tile.near == *near)
        {
            desired.remove(&tile.index);
        } else {
            commands.entity(id).despawn();
        }
    }
    let next = desired
        .into_iter()
        .min_by(|(_, a), (_, b)| a.0.total_cmp(&b.0));
    let Some((index, (_, near))) = next else {
        return;
    };
    let mut row = commands.spawn((Content, SceneryTile { index, near }));
    match world.tiles[index].stage(near) {
        Ok(file) => {
            row.insert(WorldAssetRoot(
                server.load(GltfAssetLabel::Scene(0).from_asset(file)),
            ));
        }
        Err(e) => warn!("Could not open tile {index} in {}: {e}", world.name),
    }
}
