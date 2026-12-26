use super::{Catalog, Picker, Screen, view::Subject};
use bevy::{light::NotShadowCaster, prelude::*};
use rumsim_bevy::{hud::Id, ocean_water::OceanWaterMaterial};

#[derive(Component)]
pub(super) struct Axes;

pub(super) fn axes(
    mut commands: Commands,
    s: Res<Picker>,
    c: Res<Catalog>,
    subject: Query<Entity, With<Subject>>,
    mut mounted: Query<&mut Visibility, With<Axes>>,
    mut meshes: ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<StandardMaterial>>,
) {
    if s.screen != Screen::Running {
        return;
    }
    if let Ok(mut visibility) = mounted.single_mut() {
        visibility.set_if_neq(if s.overlay.physics {
            Visibility::Inherited
        } else {
            Visibility::Hidden
        });
        return;
    }
    if !s.overlay.physics {
        return;
    }
    let Ok(owner) = subject.single() else {
        return;
    };
    let item = &c.entities[s.entity];
    let length = item.preview.distance.unwrap_or(9.) * 0.32;
    let mesh = meshes.add(Cuboid::new(length, length * 0.012, length * 0.012));
    let align = if item.links.is_empty() {
        Quat::IDENTITY
    } else {
        Quat::from_rotation_y(-super::live::GLB_FORWARD)
    };
    let mut axes = commands.spawn((
        Axes,
        ChildOf(owner),
        Transform::from_rotation(align),
        Visibility::Inherited,
    ));
    axes.with_children(|a| {
        for (axis, color) in [
            (Vec3::X, Color::srgb_u8(249, 76, 66)),
            (Vec3::NEG_Z, Color::srgb_u8(82, 224, 108)),
            (Vec3::Y, Color::srgb_u8(90, 162, 255)),
        ] {
            a.spawn((
                Mesh3d(mesh.clone()),
                MeshMaterial3d(materials.add(StandardMaterial {
                    base_color: color,
                    unlit: true,
                    ..default()
                })),
                Transform::from_translation(axis * length * 0.5)
                    .with_rotation(Quat::from_rotation_arc(Vec3::X, axis)),
                NotShadowCaster,
            ));
        }
    });
}

fn illumination(preset: &str, phase: f32) -> (Vec3, f32, f32) {
    let height = match preset {
        "sunset" => 0.105,
        "night" => -0.65,
        "moonlit" => -0.22,
        "cycle" => phase.sin(),
        _ => 0.79,
    };
    let sun = Vec3::new(0.5, height, 0.4).normalize();
    let day = ((height + 0.3) * 1.22).clamp(0., 1.);
    let lux = 550. + height.max(0.) * 7600. + day * 500.;
    (sun, day, lux)
}

pub(super) fn update(
    s: Res<Picker>,
    time: Res<Time>,
    mut phase: Local<f32>,
    mut sky: ResMut<ClearColor>,
    mut sun: Query<(&mut DirectionalLight, &mut Transform)>,
    mut water: ResMut<Assets<OceanWaterMaterial>>,
    mut shadows: ResMut<bevy::light::DirectionalLightShadowMap>,
    mut msaa: Query<&mut Msaa, With<Camera3d>>,
) {
    let settings = &s.overlay.preferences;
    let cycle = settings.value(Id::Sky) == "cycle";
    if s.screen != Screen::Running || (!s.is_changed() && (!cycle || s.paused)) {
        return;
    }
    if cycle && !s.paused {
        *phase += time.delta_secs() * 0.05236;
    }
    let (light, day, lux) = illumination(settings.value(Id::Sky), *phase);
    let dusk = (1. - (light.y - 0.1).abs() * 3.2).max(0.);
    sky.0 = Color::srgb(0.055, 0.115, 0.2)
        .mix(&Color::srgb_u8(158, 196, 222), day)
        .mix(&Color::srgb_u8(252, 164, 113), dusk);
    let quality = settings.value(Id::Quality);
    for (mut lamp, mut position) in &mut sun {
        lamp.shadow_maps_enabled = quality != "low" && light.y > 0.;
        lamp.illuminance = lux;
        lamp.color = Color::srgb(0.6, 0.76, 1.)
            .mix(&Color::WHITE, day)
            .mix(&Color::srgb(1., 0.66, 0.39), dusk);
        *position = Transform::from_translation(light.with_y(light.y.abs().max(0.08)))
            .looking_at(Vec3::ZERO, Vec3::Y);
    }
    let swell = settings.value(Id::Wind).parse::<f32>().unwrap_or(5.) * 0.09;
    for (_, material) in water.iter_mut() {
        *material = OceanWaterMaterial::new(light, day, swell, false);
    }
    let size = if quality == "high" { 4096 } else { 2048 };
    if shadows.size != size {
        shadows.size = size;
    }
    for mut level in &mut msaa {
        level.set_if_neq(match quality {
            "low" => Msaa::Off,
            _ => Msaa::Sample4,
        });
    }
}
