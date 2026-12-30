use super::{Catalog, Picker, Screen, ui};
use bevy::{
    gltf::GltfAssetLabel,
    input::mouse::{AccumulatedMouseMotion, AccumulatedMouseScroll},
    prelude::*,
};
use rumoca_lab_bevy::{
    ocean_water::{OceanWaterMaterial, Water},
    renderer::{SimulationCamera, WaterLevel, shared_layers},
};

// Resolve the named projection ports without depending on Solve slot order.
macro_rules! camera {
    ($name:ident, $ty:ty, [$($input:ident),+], [$($output:ident),+]) => {
        #[allow(non_snake_case)]
        pub(super) mod $name {
            #[allow(dead_code, unused_variables)]
            mod model {
                include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab-bevy/src/camera_", stringify!($name), ".rs"));
            }
            #[derive(Default)]
            pub struct Output { $(pub $output: $ty),+ }
            pub fn project($($input: $ty),+) -> Output {
                let mut p = model::DEFAULT_P;
                $(p[model::p_slot(stringify!($input)).expect("camera input")] = $input as f64;)+
                let mut y = [0.; model::Y_LEN];
                model::refresh_algebraics(0., &mut y, &p).expect("camera projection");
                Output {
                    $($output: y[model::y_slot(stringify!($output)).expect("camera output")] as $ty),+
                }
            }
        }
    };
}
pub(super) use camera;
pub(super) mod activity;
mod menu;
mod mount;
pub(super) mod tiles;
pub(super) mod turf;
use menu::Mount;

camera!(
    tracking,
    f32,
    [
        ax, ay, az, qx, qy, qz, qw, level, offsetX, offsetY, offsetZ, forwardX, forwardY, forwardZ,
        upX, upY, upZ
    ],
    [ox, oy, oz, fx, fy, fz, ux, uy, uz]
);

camera!(
    geo_ground,
    f32,
    [origin, clearance, measured, datum],
    [altitude]
);

camera!(
    tile_spawn,
    f32,
    [
        water,
        waterHeight,
        up,
        surfaceOffset,
        lift,
        groundLift,
        heading,
        hasHeading
    ],
    [height, yaw, compass]
);
camera!(tile_surface, f32, [water], [size, red, green, blue]);
camera!(link_axis, f32, [flu, yaw], [x, y, z, w]);

camera!(
    eye,
    f32,
    [ox, oy, oz, fx, fy, fz, ux, uy, uz, along, across, lift],
    [x, y, z]
);

camera!(
    selection,
    f64,
    [count, current, direction, prior, terminal, exterior],
    [selected, saved, changed]
);
camera!(
    motion,
    f32,
    [right, up, backward, turn, elapsed, fast, walking],
    [dx, dy, dz, yaw]
);
camera!(
    clearance,
    f32,
    [eye, surface, clearance, detached],
    [height]
);

pub(super) fn next_camera(current: usize, count: usize) -> usize {
    selection::project(count as f64, current as f64, 1., -1., 0., -1.).selected as usize
}

pub(super) fn impact_camera(
    current: usize,
    prior: &mut Option<usize>,
    terminal: bool,
    count: usize,
) -> Option<usize> {
    let choice = selection::project(
        count as f64,
        current as f64,
        0.,
        prior.map_or(-1., |v| v as f64),
        f64::from(terminal),
        0.,
    );
    *prior = (choice.saved >= 0.).then_some(choice.saved as usize);
    (choice.changed > 0.).then_some(choice.selected as usize)
}

camera!(
    gesture,
    f32,
    [x, y, keyboard, scroll, unitMode, height],
    [turnX, turnY, scale, maxTilt]
);
camera!(
    rotate,
    f32,
    [heading, elevation, dx, dy, look, minTilt, maxTilt],
    [yaw, pitch]
);
camera!(
    zoom,
    f32,
    [scale, distance, minimum, maximum, zoom, span],
    [range, level]
);
camera!(
    lens,
    f32,
    [fov, aspect, zoom, range, height],
    [level, vertical]
);
camera!(
    aim,
    f32,
    [qx, qy, qz, qw, ux, uy, uz, yaw, delta],
    [x, y, z, w]
);
camera!(
    orbit,
    f32,
    [
        distance, angle, tilt, lift, ceiling, clampFloor, surface, upAxis, origin, pan, yaw
    ],
    [along, across, up, requested, minimumHeight]
);

camera!(
    placement,
    f32,
    [
        distance, height, angle, tilt, hasHeight, hasAngle, hasTilt, walker
    ],
    [
        range,
        lift,
        azimuth,
        elevation,
        minimum,
        maximum,
        nearPlane,
        farPlane,
        field,
        seat,
        duelRange,
        duelMinimum,
        duelField
    ]
);
camera!(
    preset,
    f32,
    [
        heading,
        firstPerson,
        attached,
        overview,
        azimuth,
        elevation,
        distance
    ],
    [yaw, tilt, range]
);
camera!(
    framing,
    f32,
    [fov, aspect, portrait, framingHeight, range, nearDistance],
    [vertical, clearance]
);

impl placement::Output {
    fn pose(&self, heading: f32, view: Mount) -> (f32, f32, f32) {
        let pose = preset::project(
            heading,
            f32::from(view.onboard() || view.fixed()),
            f32::from(view.fixed()),
            f32::from(view == Mount::Overview),
            self.azimuth,
            self.elevation,
            if view == Mount::Pair {
                self.duelRange
            } else {
                self.range
            },
        );
        (pose.yaw, pose.tilt, pose.range)
    }

    fn framing(&self, aspect: f32, portrait: bool) -> framing::Output {
        framing::project(
            self.field,
            aspect,
            f32::from(portrait),
            -1.,
            0.,
            self.nearPlane,
        )
    }
}

pub(super) fn camera_input(drag: Vec2, wheel: f32) -> gesture::Output {
    gesture::project(drag.x, drag.y, 0., wheel, 3., 0.)
}

impl gesture::Output {
    pub(super) fn rotate(&self, yaw: f32, pitch: f32, limits: [f32; 2]) -> (f32, f32) {
        let next = rotate::project(yaw, pitch, self.turnX, self.turnY, 0., limits[0], limits[1]);
        (next.yaw, next.pitch)
    }

    pub(super) fn distance(&self, distance: f32, minimum: f32, maximum: f32) -> f32 {
        zoom::project(self.scale, distance, minimum, maximum, 1., distance).range
    }

    pub(super) fn elevation(&self, tilt: f32, lift: f32) -> f32 {
        orbit::project(0., 0., tilt, lift, self.maxTilt, 0., 0., 1., 0., 0., 0.).requested
    }
}

pub fn sync_water(
    runtime: Res<super::live::Runtime>,
    mut surfaces: Query<(&Water, &mut Visibility)>,
) {
    for (kind, mut visibility) in &mut surfaces {
        visibility.set_if_neq(if kind.visible(runtime.surface.as_ref()) {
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
    pub distance: f32,
    mount: placement::Output,
    view: Mount,
    zoom: f32,
    preset: (usize, u32),
}

fn spawn_grid(
    commands: &mut Commands,
    meshes: &mut Assets<Mesh>,
    materials: &mut Assets<StandardMaterial>,
) {
    use bevy::{
        asset::RenderAssetUsages,
        mesh::{Indices, PrimitiveTopology},
    };
    use rumoca_lab::scenery::ground::ground_mesh;

    let grid = ground_mesh(None, None, None, None, None, None).expect("reference grid");
    for batch in grid {
        let mesh = Mesh::new(
            PrimitiveTopology::TriangleList,
            RenderAssetUsages::default(),
        )
        .with_inserted_attribute(Mesh::ATTRIBUTE_POSITION, batch.vertices().to_vec())
        .with_inserted_attribute(Mesh::ATTRIBUTE_NORMAL, batch.normals())
        .with_inserted_indices(Indices::U32(batch.triangles().to_vec()));
        let [r, g, b] = batch.rgb();
        let paint = StandardMaterial {
            base_color: Color::linear_rgb(r, g, b),
            unlit: true,
            ..default()
        };
        commands.spawn((
            Content,
            Mesh3d(meshes.add(mesh)),
            MeshMaterial3d(materials.add(paint)),
            Transform::from_rotation(Quat::from_rotation_x(-std::f32::consts::FRAC_PI_2)),
            bevy::light::NotShadowCaster,
        ));
    }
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
    mut level: ResMut<WaterLevel>,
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
    let site = c.worlds[s.world].preview.surface();
    let datum = site.level;
    level.set_if_neq(WaterLevel(datum.filter(|_| s.screen == Screen::Running)));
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
    let preview = &item.preview;
    let water = level.0.is_some();
    let surface = tile_surface::project(f32::from(water));
    let spawn = tile_spawn::project(
        f32::from(water),
        level.0.unwrap_or_default(),
        if editor { 0. } else { up },
        point.surface_offset,
        preview.lift,
        preview.ground_lift.unwrap_or(preview.lift),
        point.heading.unwrap_or_default(),
        f32::from(point.heading.is_some()),
    );
    let yaw = spawn.yaw;
    if editor {
        origin = Vec3::ZERO;
        clear.0 = Color::srgb_u8(31, 62, 72)
    } else {
        clear.0 = Color::srgb_u8(surface.red as u8, surface.green as u8, surface.blue as u8);
        for file in w.files.iter().filter(|_| !same_world) {
            let mut layer = commands.spawn((
                Content,
                super::ready::InitialVisual::default(),
                WorldAssetRoot(server.load(GltfAssetLabel::Scene(0).from_asset(file.clone()))),
            ));
            if !w.tiles.is_empty() {
                layer.insert(turf::StaticLayer);
            }
        }
    }
    if !same_world && !editor && site.grid {
        spawn_grid(&mut commands, &mut meshes, &mut materials);
    } else if !same_world && (editor || water || (w.files.is_empty() && w.tiles.is_empty())) {
        let height = level.0.unwrap_or_default();
        let transform = Transform::from_xyz(origin.x, height, origin.z);
        if water {
            let sunlight = Vec3::new(5., 8., 4.).normalize();
            let animated = OceanWaterMaterial::new(sunlight, 1., 0.45, false);
            for (kind, mesh, material) in Water::layers(animated) {
                commands.spawn((
                    Content,
                    kind,
                    Mesh3d(meshes.add(mesh)),
                    transform,
                    shared_layers(),
                    bevy::camera::visibility::NoFrustumCulling,
                    bevy::light::NotShadowCaster,
                    MeshMaterial3d(seas.add(material)),
                ));
            }
        } else {
            let color = if editor {
                Color::srgb_u8(54, 88, 96)
            } else {
                Color::srgb_u8(106, 118, 122)
            };
            commands.spawn((
                Content,
                Mesh3d(meshes.add(Plane3d::default().mesh().size(surface.size, surface.size))),
                MeshMaterial3d(materials.add(color)),
                transform,
            ));
        }
    }
    let mount = placement::project(
        preview.distance.unwrap_or_default(),
        preview.height.unwrap_or_default(),
        point.orbit_angle.unwrap_or_default(),
        point.orbit_tilt.unwrap_or_default(),
        f32::from(preview.height.is_some()),
        f32::from(point.orbit_angle.is_some()),
        f32::from(point.orbit_tilt.is_some()),
        item.camera_access(None).project().walking as f32,
    );
    let (azimuth, tilt, distance) = if editor {
        (-0.18, 0.06, 2.7)
    } else {
        mount.pose(yaw, Mount::Follow)
    };
    *look = Look {
        yaw: azimuth,
        tilt,
        distance,
        mount,
        zoom: 1.,
        ..default()
    };
    origin.y = spawn.height;
    let heading = yaw + item.link_yaw();

    let mut subject = commands.spawn((
        Content,
        Subject,
        tiles::Track::default(),
        tiles::Patch::new(w, point.position),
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
            super::ready::InitialVisual::default(),
            WorldAssetRoot(scene),
            Transform::from_rotation(rotation).with_scale(Vec3::splat(scale)),
        ));
    }
}

pub fn wardrobe(
    s: Res<Picker>,
    c: Res<Catalog>,
    parents: Query<&ChildOf>,
    subjects: Query<(), With<Subject>>,
    mut nodes: Query<(Entity, Ref<Name>, &mut Visibility, &Children)>,
    parts: Query<&MeshMaterial3d<StandardMaterial>>,
    mut materials: ResMut<Assets<StandardMaterial>>,
) {
    use super::menu::wardrobe as w;

    if c.entities[s.entity].preview.wardrobe_scene.is_none() {
        return;
    }
    for (entity, name, mut visible, children) in &mut nodes {
        if !s.is_changed() && !name.is_added() {
            continue;
        }
        if !parents
            .iter_ancestors(entity)
            .any(|id| subjects.contains(id))
        {
            continue;
        }
        let name = name.as_str();
        let clothing = w::SHIRTS.contains(&name);
        if clothing || (!name.is_empty() && w::HAIR_MESHES.contains(&name)) {
            let show = name == w::HAIR_MESHES[s.hair] || name == w::SHIRTS[s.shirt];
            *visible = if show {
                Visibility::Inherited
            } else {
                Visibility::Hidden
            };
        }
        let rgb = if clothing {
            w::SHIRT_COLORS[s.color]
        } else if name == w::BODY_NODE {
            w::SKIN_COLORS[s.skin]
        } else {
            continue;
        };
        let [_, red, green, blue] = rgb.to_be_bytes();
        for child in children.iter() {
            if let Ok(handle) = parts.get(child)
                && let Some(mut m) = materials.get_mut(&handle.0)
            {
                m.base_color = Color::srgb_u8(red, green, blue);
            }
        }
    }
}
fn orbit_eye(focus: Vec3, yaw: f32, tilt: f32, distance: f32, floor: f32) -> Vec3 {
    let offset = orbit::project(
        distance, yaw, tilt, 0., tilt, 1., floor, 1., focus.y, 0., 0.,
    );
    // Desktop azimuth starts on the south axis. The orbit mount is level.
    let eye = eye::project(
        focus.x,
        focus.y,
        focus.z,
        0.,
        0.,
        1.,
        0.,
        1.,
        0.,
        offset.along,
        offset.across,
        offset.up,
    );
    let y = clearance::project(eye.y, offset.minimumHeight, 0., 0.).height;
    Vec3::new(eye.x, y, eye.z)
}

pub fn navigate(
    s: Res<Picker>,
    runtime: Res<super::live::Runtime>,
    catalog: Res<Catalog>,
    mut look: ResMut<Look>,
    keys: Res<ButtonInput<KeyCode>>,
    time: Res<Time>,
    mouse: Res<ButtonInput<MouseButton>>,
    pad: Res<super::pad::Pad>,
    motion: Res<AccumulatedMouseMotion>,
    wheel: Res<AccumulatedMouseScroll>,
    mut subjects: Query<(&mut Transform, &mut Visibility), With<Subject>>,
    mut camera: Single<&mut Transform, (With<super::SimulationCamera>, Without<Subject>)>,
) {
    let Ok((mut pose, mut visible)) = subjects.single_mut() else {
        return;
    };
    let editor = s.screen == Screen::Editor;
    let entity = &catalog.entities[s.entity];
    let preset = (s.overlay.view, s.overlay.camera_reset);
    if !editor && look.preset != preset {
        let forward = super::live::forward(&pose, entity.link_yaw());
        let heading = super::planet::world_focus::project(forward.x, -forward.z, forward.y).heading;
        look.preset = preset;
        look.view = s.camera_choice(&catalog).mount;
        look.zoom = 1.;
        (look.yaw, look.tilt, look.distance) = look.mount.pose(heading, look.view);
    }
    let input = camera_input(motion.delta, pad.zoom(wheel.delta.y));
    let world_zoom = super::planet::zoom(look.distance);
    if !pad.active() && mouse.pressed(MouseButton::Left) && world_zoom.regional == 0. {
        if look.orbit() {
            (look.yaw, look.tilt) =
                input.rotate(look.yaw, look.tilt, [-input.maxTilt, input.maxTilt]);
        } else {
            let gaze = rotate::project(look.yaw, -look.tilt, input.turnX, input.turnY, 1., 0., 0.);
            (look.yaw, look.tilt) = (gaze.yaw, -gaze.pitch);
        }
    }
    if !look.orbit() {
        look.zoom = zoom::project(input.scale, 0., 0., 0., look.zoom, 0.).level;
    } else {
        look.distance = input.distance(
            look.distance,
            if editor {
                0.4
            } else if look.pair() {
                look.mount.duelMinimum
            } else {
                look.mount.minimum
            },
            if !editor && look.orbit() && super::planet::available(&catalog.worlds[s.world]) {
                world_zoom.maximum as f32
            } else {
                look.mount.maximum
            },
        );
    }
    if !editor && !s.paused && entity.id == "none" {
        let axis = |a, b| i32::from(keys.pressed(a)) as f32 - i32::from(keys.pressed(b)) as f32;
        let walk = motion::project(
            axis(KeyCode::KeyE, KeyCode::KeyQ),
            0.,
            axis(KeyCode::KeyS, KeyCode::KeyW),
            axis(KeyCode::KeyA, KeyCode::KeyD),
            time.delta_secs(),
            0.,
            1.,
        );
        look.yaw += walk.yaw;
        let camera_yaw = Quat::from_rotation_y(look.yaw);
        pose.rotation = camera_yaw;
        pose.translation += camera_yaw * Vec3::new(walk.dx, walk.dy, walk.dz);
    }
    if look.fixed() {
        let mount = look.view.camera(&s, &catalog);
        *visible = if mount.is_some_and(|m| m.show_body) {
            Visibility::Inherited
        } else {
            Visibility::Hidden
        };
        let mut root = *pose;
        root.rotation *= Quat::from_rotation_y(-entity.link_yaw());
        let mut seat = mount::tracked_pose(mount, look.mount.seat, root, look.yaw, -look.tilt);
        seat.rotation *= pad.controller.orientation();
        **camera = seat;
        return;
    }
    *visible = if look.onboard() {
        Visibility::Hidden
    } else {
        Visibility::Inherited
    };
    let yaw = look.yaw + pad.controller.look.x;
    let tilt = if look.onboard() {
        look.tilt - pad.controller.look.y
    } else {
        input.elevation(look.tilt, pad.controller.look.y)
    };
    let rot = Quat::from_rotation_y(yaw) * Quat::from_rotation_x(-tilt);
    let mut focus = pose.translation + Vec3::Y * look.mount.lift;
    if editor {
        focus -= rot * Vec3::X * 0.49;
    }
    let pos = if look.onboard() {
        pose.translation + Vec3::Y * look.mount.seat
    } else {
        let ground = if editor {
            0.
        } else {
            let clearance = runtime.terrain_clearance();
            geo_ground::project(
                pose.translation.y,
                clearance.unwrap_or_default(),
                f32::from(clearance.is_some()),
                catalog.worlds[s.world]
                    .preview
                    .water_height
                    .unwrap_or_default(),
            )
            .altitude
        };
        orbit_eye(
            focus,
            yaw,
            tilt,
            super::planet::zoom(look.distance).localDistance as f32,
            ground + look.mount.framing(1., false).clearance,
        )
    };
    **camera = Transform::from_translation(pos).with_rotation(rot);
}

#[derive(Component)]
pub struct SceneryTile {
    index: usize,
    layer: super::catalog::TileLayer,
}

pub fn stream_tiles(
    mut stream: tiles::Stream,
    runtime: Res<super::live::Runtime>,
    picker: Res<Picker>,
    catalog: Res<Catalog>,
    mut subject: Query<(&Transform, &mut tiles::Track, &mut tiles::Patch), With<Subject>>,
    camera: Single<(&mut Projection, &Transform), With<SimulationCamera>>,
    mut look: ResMut<Look>,
) {
    let (mut projection, eye) = camera.into_inner();
    if let Projection::Perspective(ref mut perspective) = *projection {
        if picker.screen == Screen::Running && look.mount.field > 0. {
            let mount = look.view.camera(&picker, &catalog);
            let frame = look.mount.framing(perspective.aspect_ratio, look.orbit());
            let fov = if let Some(mount) = mount {
                mount.field(
                    perspective.aspect_ratio,
                    eye.translation,
                    subject.single().ok().map(|(pose, ..)| pose),
                )
            } else if look.pair() {
                framing::project(
                    look.mount.duelField,
                    perspective.aspect_ratio,
                    1.,
                    -1.,
                    0.,
                    look.mount.nearPlane,
                )
                .vertical
            } else {
                frame.vertical
            };
            perspective.fov = look.field(fov, perspective.aspect_ratio).to_radians();
            perspective.near = mount.and_then(|m| m.near).unwrap_or(look.mount.nearPlane);
            perspective.far = perspective.far.max(look.mount.farPlane);
        } else {
            perspective.fov = std::f32::consts::FRAC_PI_4;
            perspective.near = (look.distance * 0.05).clamp(0.002, 0.1);
        }
    }
    let world = &catalog.worlds[picker.world];
    if picker.screen != Screen::Running || world.tiles.is_empty() {
        return;
    }
    let Ok((subject, mut track, mut patch)) = subject.single_mut() else {
        return;
    };
    let route = track.observe(subject.translation, runtime.time);
    stream.update(world, &mut patch, route, eye, &projection);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn lifting_both_bows_hides_only_spray_until_the_next_release() {
        use rumoca_lab::water::{CELLS, Sampler};
        let mut sampler = Sampler::default();
        let mut fields = [0.; 6 + 3 + 14 * 6];
        fields[7] = 6.;
        for stations in fields[9..].chunks_exact_mut(42) {
            for (index, section) in stations.chunks_exact_mut(6).enumerate() {
                section[0] = index as f64 - 3.;
                section[2] = if index == 6 { 0.12 } else { -0.02 };
                section[4] = section[0] + 0.25;
            }
        }
        let sample = |sampler: &mut Sampler, time, fields: &[f64]| {
            sampler
                .read_fields(time, [time, 0., 0.], fields, &[0.; CELLS], false)
                .unwrap()
        };
        let mut app = App::new();
        app.init_resource::<super::super::live::Runtime>()
            .add_systems(Update, sync_water);
        let sea = app
            .world_mut()
            .spawn((Water::Surface, Visibility::Hidden))
            .id();
        let spray = app
            .world_mut()
            .spawn((Water::Spray, Visibility::Hidden))
            .id();
        let mut draw = |surface, expected| {
            app.world_mut()
                .resource_mut::<super::super::live::Runtime>()
                .surface = surface;
            app.update();
            assert_eq!(app.world().get(sea), Some(&Visibility::Inherited));
            assert_eq!(app.world().get(spray), Some(&expected));
        };
        draw(None, Visibility::Hidden);
        draw(
            Some(sample(&mut sampler, 0., &fields)),
            Visibility::Inherited,
        );
        sample(&mut sampler, 0.5, &fields);
        let dry = sample(&mut sampler, 0.6, &[0.; 6 + 3 + 14 * 6]);
        let release = dry.release.as_ref().unwrap();
        assert!(release.tracks.iter().flatten().any(|p| p[2] > 0.));
        draw(Some(dry), Visibility::Hidden);
        draw(
            Some(sample(&mut sampler, 0.7, &fields)),
            Visibility::Inherited,
        );
    }

    #[test]
    fn cycling_wraps_and_repeated_impacts_preserve_the_original_seat() {
        assert_eq!(next_camera(2, 3), 0);
        assert_eq!(next_camera(1, 5), 2);
        assert_eq!(next_camera(0, 1), 0);
        let mut prior = None;
        assert_eq!(impact_camera(1, &mut prior, true, 3), Some(0));
        assert_eq!(impact_camera(2, &mut prior, true, 3), None);
        assert_eq!(impact_camera(2, &mut prior, false, 3), Some(1));
        assert_eq!(impact_camera(1, &mut prior, false, 3), None);
        assert!(prior.is_none());
    }

    #[test]
    fn walking_limits_stalls_and_diagonals_without_clipping_free_flight() {
        let walk = motion::project(1., 0., -1., 1., 0.25, 0., 1.);
        assert!((walk.dx.hypot(walk.dz) - 0.8).abs() < 1e-6);
        assert!((walk.yaw - 0.19).abs() < 1e-6);
        let fly = motion::project(1., 0., -1., 0., 0.25, 1., 0.);
        assert!((fly.dx.hypot(fly.dz) - 6.).abs() < 1e-6);
        assert_eq!(clearance::project(1., 2., 0.35, 1.).height, 2.2);
    }

    #[test]
    fn screen_motion_and_scroll_preserve_the_mount_limits() {
        let input = camera_input(Vec2::new(10., -20.), 1.);
        assert_eq!(
            input.rotate(0., 0., [-input.maxTilt, input.maxTilt]),
            (-0.08, -0.12)
        );
        assert!((input.distance(4., 1., 20.) - 4. * (-0.12_f32).exp()).abs() < 1e-6);
        assert_eq!(input.distance(1., 1., 20.), 1.);
        assert_eq!(camera_input(Vec2::ZERO, -10000.).distance(4., 1., 20.), 20.);
        assert_eq!(input.elevation(0., std::f32::consts::FRAC_PI_2), 1.565);
    }

    #[test]
    fn placement_and_reset_use_the_same_forward_axis() {
        let mount = placement::project(4., 0., 0., 0., 1., 1., 1., 1.);
        assert_eq!((mount.lift, mount.seat), (0., 1.61));
        assert_eq!(mount.farPlane, 24_000.);
        assert_eq!(geo_ground::project(100., 35., 1., 10.).altitude, 65.);
        assert_eq!(geo_ground::project(100., 35., 0., -2.).altitude, -2.);
        for heading in [0., 1., -2.] {
            let body = Transform::from_rotation(Quat::from_rotation_y(
                heading + super::super::live::GLB_FORWARD,
            ));
            let forward = super::super::live::forward(&body, super::super::live::GLB_FORWARD);
            let reset =
                super::super::planet::world_focus::project(forward.x, -forward.z, forward.y);
            for angle in [heading, reset.heading] {
                let (yaw, tilt, range) = mount.pose(angle, Mount::Follow);
                let eye = orbit_eye(Vec3::ZERO, yaw, tilt, range, -1.);
                assert!(eye.distance(forward * 4.) < 1e-5);
            }
        }
        assert_eq!(mount.pose(0., Mount::Overview).2, 20.);
        assert_eq!(mount.pose(1., Mount::Onboard(Some(0))), (0., 0., 4.));
        assert_eq!(mount.pose(1., Mount::Onboard(None)), (0., 0., 4.));
        let (yaw, tilt, range) = mount.pose(1., Mount::Walking);
        assert!((yaw - 1. - 1.5 * std::f32::consts::PI).abs() < 1e-6);
        assert_eq!((tilt, range), (0., 4.));
        assert_eq!(mount.framing(0.5, false).vertical, 48.);
        assert!(mount.framing(0.5, true).vertical > 80.);
    }

    #[test]
    fn orbit_clears_ground_and_passes_below_a_flying_subject() {
        let low = orbit_eye(Vec3::Y * 2., 0., -1.565, 20., 0.16);
        assert!((low.y - 0.16).abs() < 1e-5 && low.z > 19.);
        let high = orbit_eye(Vec3::Y * 100., 0., -1.565, 20., 0.16);
        assert!((high.y - 80.).abs() < 1e-3);
    }
}
