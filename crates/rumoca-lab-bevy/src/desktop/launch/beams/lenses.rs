//! Attach the generated lamp channels to the controlled vehicle's articulated lenses.
use super::super::{Catalog, Picker, SimulationCamera, view::Subject};
use super::{LAMPS, Lamp, Runtime};
use bevy::{
    asset::RenderAssetUsages,
    camera::primitives::Aabb,
    light::NotShadowCaster,
    prelude::*,
    render::render_resource::{Extent3d, TextureDimension, TextureFormat},
    transform::TransformSystems,
};
use rumoca_lab::earth::beams::{lamp_flare, lens_power};
use rumoca_lab_bevy::renderer::MaterialSync;

pub(crate) fn register(app: &mut App) {
    app.add_systems(
        PostUpdate,
        (bind, illuminate)
            .chain()
            .before(TransformSystems::Propagate)
            .before(MaterialSync),
    )
    .add_systems(
        PostUpdate,
        face_camera
            .after(TransformSystems::Propagate)
            .before(MaterialSync),
    );
}

#[derive(Component)]
struct Lens {
    lamp: &'static Lamp,
    surface: Handle<StandardMaterial>,
    halo: Handle<StandardMaterial>,
    power: Option<f32>,
}

struct Flare {
    plane: Handle<Mesh>,
    texture: Handle<Image>,
}

impl Flare {
    fn new(meshes: &mut Assets<Mesh>, images: &mut Assets<Image>) -> Self {
        let image = Image::new(
            Extent3d {
                width: 64,
                height: 64,
                depth_or_array_layers: 1,
            },
            TextureDimension::D2,
            lamp_flare(),
            TextureFormat::Rgba8UnormSrgb,
            RenderAssetUsages::default(),
        );
        Self {
            plane: meshes.add(Rectangle::default()),
            texture: images.add(image),
        }
    }
}

fn lookup(
    entity: Entity,
    model: &str,
    subject: Entity,
    names: &Query<&Name>,
    parents: &Query<&ChildOf>,
) -> Option<&'static Lamp> {
    let mut found = None;
    for id in std::iter::once(entity).chain(parents.iter_ancestors(entity)) {
        if id == subject {
            return found;
        }
        if found.is_none()
            && let Ok(name) = names.get(id)
        {
            found = LAMPS.iter().find(|lamp| {
                !lamp.lens.is_empty() && lamp.entity == model && lamp.lens == name.as_str()
            });
        }
    }
    None
}

fn bind(
    mut commands: Commands,
    catalog: Res<Catalog>,
    picker: Res<Picker>,
    subject: Query<Entity, With<Subject>>,
    nodes: Query<(Entity, &MeshMaterial3d<StandardMaterial>, Option<&Aabb>), Added<Mesh3d>>,
    names: Query<&Name>,
    parents: Query<&ChildOf>,
    mut materials: ResMut<Assets<StandardMaterial>>,
    mut images: ResMut<Assets<Image>>,
    mut meshes: ResMut<Assets<Mesh>>,
    mut shared: Local<Option<Flare>>,
) {
    let Ok(owner) = subject.single() else { return };
    let model = &catalog.entities[picker.entity].model;
    if !LAMPS
        .iter()
        .any(|lamp| lamp.entity == *model && !lamp.lens.is_empty())
    {
        return;
    }
    for (entity, original, bounds) in &nodes {
        let Some(lamp) = lookup(entity, model, owner, &names, &parents) else {
            continue;
        };
        let Some(material) = materials.get(&original.0).cloned() else {
            continue;
        };
        let surface = materials.add(material);
        commands
            .entity(entity)
            .insert(MeshMaterial3d(surface.clone()));
        let flare = shared.get_or_insert_with(|| Flare::new(&mut meshes, &mut images));
        let halo = materials.add(StandardMaterial {
            base_color_texture: Some(flare.texture.clone()),
            alpha_mode: AlphaMode::Add,
            unlit: true,
            ..default()
        });
        let center = bounds.map_or(Vec3::ZERO, |aabb| aabb.center.into());
        let transform = Transform::from_translation(center + Vec3::Y * lamp.lift)
            .with_scale(Vec3::splat(lamp.diameter));
        commands.entity(entity).with_child((
            Lens {
                lamp,
                surface,
                halo: halo.clone(),
                power: None,
            },
            Mesh3d(flare.plane.clone()),
            MeshMaterial3d(halo),
            NotShadowCaster,
            transform,
            Visibility::Hidden,
        ));
    }
}

fn illuminate(
    runtime: Res<Runtime>,
    mut lamps: Query<(&mut Lens, &mut Visibility)>,
    mut materials: ResMut<Assets<StandardMaterial>>,
) {
    for (mut lens, mut visibility) in &mut lamps {
        let lamp = lens.lamp;
        let power = runtime
            .read(&lamp.power)
            .or_else(|| {
                (!lamp.alternate.is_empty())
                    .then(|| runtime.read(&lamp.alternate))
                    .flatten()
            })
            .unwrap_or(0.);
        if lens.power == Some(power) {
            continue;
        }
        lens.power = Some(power);
        let mut response = [0.; 2];
        lens_power(f64::from(power), lamp.emission, lamp.opacity, &mut response)
            .expect("generated lens response");
        let [emission, opacity] = response;
        let tint = lamp.tint();
        if let Some(mut surface) = materials.get_mut(&lens.surface) {
            surface.emissive = tint * emission;
        }
        if let Some(mut halo) = materials.get_mut(&lens.halo) {
            halo.base_color = tint.with_alpha(opacity).into();
        }
        *visibility = if opacity > 0. {
            Visibility::Inherited
        } else {
            Visibility::Hidden
        };
    }
}

fn face_camera(
    camera: Single<&GlobalTransform, (With<SimulationCamera>, Without<Lens>)>,
    mut lights: Query<(&mut GlobalTransform, &Visibility), With<Lens>>,
) {
    for (mut global, visibility) in &mut lights {
        if *visibility != Visibility::Hidden {
            let facing = Transform::from_translation(global.translation())
                .with_scale(global.scale())
                .with_rotation(camera.rotation());
            global.set_if_neq(facing.into());
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use bevy::ecs::system::RunSystemOnce;

    #[test]
    fn only_the_controlled_aircraft_uses_the_lamp_channel() {
        let mut world = World::new();
        let owner = world.spawn_empty().id();
        let other = world.spawn_empty().id();
        let node = world
            .spawn((Name::new("Navigation lens Left"), ChildOf(owner)))
            .id();
        let mesh = world.spawn(ChildOf(node)).id();
        let lamp = world
            .run_system_once(move |names: Query<&Name>, parents: Query<&ChildOf>| {
                let find = |subject| {
                    lookup(
                        mesh,
                        "RumPakStd.Entities.F16.F16",
                        subject,
                        &names,
                        &parents,
                    )
                };
                assert!(find(other).is_none());
                find(owner).expect("raw glTF node name")
            })
            .unwrap();
        assert_eq!(lamp.power, "navigationLight");
    }

    #[test]
    fn halo_faces_the_eye_without_moving_off_its_lens() {
        let mut world = World::new();
        let rotation = Quat::from_rotation_y(0.72);
        world.spawn((SimulationCamera, GlobalTransform::from_rotation(rotation)));
        let lamp = LAMPS.iter().find(|lamp| lamp.lens == "TailStrobe").unwrap();
        let transform = Transform::from_xyz(-4., 2., 3.).with_scale(Vec3::splat(lamp.diameter));
        let halo = world
            .spawn((
                Lens {
                    lamp,
                    surface: default(),
                    halo: default(),
                    power: Some(1.),
                },
                GlobalTransform::from(transform),
                Visibility::Inherited,
            ))
            .id();
        world.run_system_once(face_camera).unwrap();
        let actual = world.get::<GlobalTransform>(halo).unwrap();
        assert_eq!(actual.translation(), transform.translation);
        assert!(actual.scale().abs_diff_eq(transform.scale, 1e-6));
        assert!(actual.rotation().abs_diff_eq(rotation, 1e-6));
    }
}
