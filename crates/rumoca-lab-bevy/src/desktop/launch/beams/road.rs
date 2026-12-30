//! Bind the drive panel's authored lamp materials and glTF beam pivots.
use super::super::{Catalog, Picker, Screen, controls::Keyboard, view::Subject};
use super::{EarthView, Runtime};
use bevy::{gltf::GltfMaterialName, prelude::*, transform::TransformSystems};
use rumoca_lab::{Buttons, earth::beams::RoadLights};
use rumoca_lab_bevy::renderer::MaterialSync;
use serde::Deserialize;
use std::sync::LazyLock;

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Lighting {
    light_entity: String,
    light_key: String,
    light_modes: Vec<[String; 2]>,
    light_materials: Vec<[String; 2]>,
    beam_color: String,
    beam_origins: Vec<String>,
}

static LIGHTS: LazyLock<Lighting> = LazyLock::new(|| {
    #[derive(Deserialize)]
    struct Drive {
        lighting: Lighting,
    }
    serde_json::from_str::<Drive>(include_str!(concat!(
        env!("OUT_DIR"),
        "/packages/lab/viewer/generated/drive.json"
    )))
    .expect("generated drive panel")
    .lighting
});

#[derive(Component)]
struct Lens {
    channel: &'static str,
    color: LinearRgba,
    surface: Handle<StandardMaterial>,
}

#[derive(Component)]
struct Pivot;

#[derive(Resource, Default)]
struct Switch {
    driver: Option<Entity>,
    mode: usize,
}

pub(super) fn register(app: &mut App) {
    app.init_resource::<Switch>().add_systems(
        PostUpdate,
        (select, bind, illuminate)
            .chain()
            .after(TransformSystems::Propagate)
            .before(MaterialSync),
    );
}

fn select(
    catalog: Res<Catalog>,
    picker: Res<Picker>,
    subject: Query<Entity, With<Subject>>,
    keys: Res<ButtonInput<KeyCode>>,
    mut switch: ResMut<Switch>,
) {
    let driver = subject.single().ok().filter(|_| {
        picker.screen == Screen::Running
            && catalog.entities[picker.entity].id == LIGHTS.light_entity
    });
    if switch.driver != driver {
        switch.driver = driver;
        switch.mode = 0;
    }
    if driver.is_some() && Keyboard(&keys).tapped(&LIGHTS.light_key) {
        switch.mode = (switch.mode + 1) % LIGHTS.light_modes.len();
    }
}

fn bind(
    mut commands: Commands,
    switch: Res<Switch>,
    parents: Query<&ChildOf>,
    mounts: Query<(Entity, &Name), Added<Name>>,
    mut lenses: Query<
        (
            Entity,
            &GltfMaterialName,
            &mut MeshMaterial3d<StandardMaterial>,
        ),
        Added<GltfMaterialName>,
    >,
    mut materials: ResMut<Assets<StandardMaterial>>,
) {
    let Some(driver) = switch.driver else { return };
    let attached = |id| {
        parents
            .iter_ancestors(id)
            .any(|ancestor| ancestor == driver)
    };
    for (id, name) in &mounts {
        if LIGHTS.beam_origins.iter().any(|s| s == name.as_str()) && attached(id) {
            commands.entity(id).insert(Pivot);
        }
    }
    for (id, name, mut handle) in &mut lenses {
        let Some([channel, color]) = LIGHTS
            .light_materials
            .iter()
            .find(|[key, _]| *key == name.0)
        else {
            continue;
        };
        if !attached(id) {
            continue;
        }
        let Some(surface) = materials.get(&handle.0).cloned() else {
            continue;
        };
        handle.0 = materials.add(surface);
        commands.entity(id).insert(Lens {
            channel,
            color: Srgba::hex(color).expect("drive panel lens color").into(),
            surface: handle.0.clone(),
        });
    }
}

fn illuminate(
    runtime: Res<Runtime>,
    switch: Res<Switch>,
    mut view: ResMut<EarthView>,
    lenses: Query<&Lens>,
    mounts: Query<&GlobalTransform, With<Pivot>>,
    mut materials: ResMut<Assets<StandardMaterial>>,
) {
    if switch.driver.is_none() {
        return;
    }
    let sun = view.frame[1];
    let lights = RoadLights::evaluate(
        switch.mode,
        if sun.w > 0. { sun.z } else { 1. },
        runtime.read("braking").unwrap_or_default(),
        runtime.read("gear").unwrap_or_default(),
    );
    for lens in &lenses {
        let color = lens.color * lights.channel(lens.channel);
        if materials
            .get(&lens.surface)
            .is_some_and(|m| m.emissive != color)
            && let Some(mut surface) = materials.get_mut(&lens.surface)
        {
            surface.emissive = color;
        }
    }
    view.frame[7].z = 0.;
    let intensity = lights.channel("intensity");
    if intensity == 0. {
        return;
    }
    let tint: LinearRgba = Srgba::hex(&LIGHTS.beam_color)
        .expect("drive panel beam color")
        .into();
    let rgb = Vec3::new(tint.red, tint.green, tint.blue) * intensity;
    let axis = Vec3::new(0., -lights.channel("drop"), -lights.channel("forward")).normalize();
    for mount in &mounts {
        view.push_beam(
            mount.translation().extend(lights.channel("reach")),
            (mount.rotation() * axis).extend(lights.channel("outerCos")),
            rgb.extend(lights.channel("innerCos")),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use bevy::ecs::system::RunSystemOnce;

    #[test]
    fn controller_switches_its_own_lenses_and_beam_pivots_only() {
        let mut world = World::new();
        let driver = world.spawn_empty().id();
        let other = world.spawn_empty().id();
        world.insert_resource(Switch {
            driver: Some(driver),
            mode: 0,
        });
        world.init_resource::<Runtime>();
        world.init_resource::<EarthView>();
        world.resource_mut::<EarthView>().frame[1] = Vec4::W;
        let mut materials = Assets::<StandardMaterial>::default();
        let shared = materials.add(StandardMaterial::default());
        world.insert_resource(materials);
        let mut meshes = Vec::new();
        for owner in [driver, other] {
            for name in &LIGHTS.beam_origins {
                world.spawn((
                    ChildOf(owner),
                    Name::new(name.clone()),
                    GlobalTransform::IDENTITY,
                ));
            }
            let mesh = world.spawn((
                ChildOf(owner),
                GltfMaterialName("Headlights".into()),
                MeshMaterial3d(shared.clone()),
            ));
            meshes.push(mesh.id());
        }
        world.run_system_once(bind).unwrap();
        world.run_system_once(illuminate).unwrap();
        assert_eq!(world.resource::<EarthView>().frame[7].z, 2.);
        let material = |id| &world.get::<MeshMaterial3d<StandardMaterial>>(id).unwrap().0;
        assert_ne!(material(meshes[0]), &shared);
        assert_eq!(material(meshes[1]), &shared);
        let private = material(meshes[0]).clone();
        assert!(
            world
                .resource::<Assets<StandardMaterial>>()
                .get(&private)
                .unwrap()
                .emissive
                .red
                > 0.
        );
        // Raster replaces the mesh material after the first illumination pass.
        world
            .entity_mut(meshes[0])
            .remove::<MeshMaterial3d<StandardMaterial>>();
        world.resource_mut::<Switch>().mode = 1;
        world.run_system_once(illuminate).unwrap();
        assert_eq!(world.resource::<EarthView>().frame[7].z, 0.);
        assert_eq!(
            world
                .resource::<Assets<StandardMaterial>>()
                .get(&private)
                .unwrap()
                .emissive
                .red,
            0.
        );
    }

    #[test]
    fn road_switch_and_materials_bind_all_optics_channels() {
        assert!(!LIGHTS.light_modes.is_empty());
        for mode in 0..LIGHTS.light_modes.len() {
            let lights = RoadLights::evaluate(mode, 0., 1., -1.);
            for [name, color] in &LIGHTS.light_materials {
                assert!(Srgba::hex(color).is_ok());
                assert!(lights.channel(name).is_finite());
            }
        }
        assert!(Srgba::hex(&LIGHTS.beam_color).is_ok());
        assert_eq!(LIGHTS.beam_origins.len(), 2);
    }
}
