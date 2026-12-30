use super::{Catalog, Picker, Screen, view::Subject};
use bevy::{
    light::{CascadeShadowConfig, CascadeShadowConfigBuilder, NotShadowCaster},
    prelude::*,
};
use rumoca_lab::{
    actions::{Id, SkyChoice, graphics_choice, sky_choice},
    earth::{Lighting, SkyStyle},
};
use rumoca_lab_bevy::{
    earth::{ambient_brightness, key_lux},
    ocean_water::OceanWaterMaterial,
};

super::view::camera!(
    sun_shadow,
    f32,
    [span, size, sunUp],
    [enabled, normalTexels, nearDepthOffset, nearSplit, farSplit]
);

pub(super) fn sun_cascades() -> CascadeShadowConfig {
    // The split distances are independent of the selected map size and sky.
    let fit = sun_shadow::project(0., 0., 0.);
    CascadeShadowConfigBuilder {
        num_cascades: 3,
        first_cascade_far_bound: fit.nearSplit,
        maximum_distance: fit.farSplit,
        ..default()
    }
    .build()
}

fn fit_sun(lamp: &mut DirectionalLight, span: Option<f32>, size: usize, up: f32) {
    let fit = sun_shadow::project(span.unwrap_or_default(), size as f32, up);
    // Bevy shares a single light-axis offset across all cascades. A bias
    // sized for the entire district lifts the receiver above tires and skids.
    lamp.shadow_depth_bias = fit.nearDepthOffset;
    if span.is_some() {
        lamp.shadow_maps_enabled = fit.enabled > 0.;
        // Bevy's default Gaussian kernel spans two texels on either side.
        // It measures the bias in texel diagonals within each cascade.
        const FILTER_RADIUS: f32 = 2.;
        lamp.shadow_normal_bias =
            fit.normalTexels * FILTER_RADIUS * std::f32::consts::FRAC_1_SQRT_2;
    } else {
        lamp.shadow_maps_enabled = size > 0 && up > 0.;
        lamp.shadow_normal_bias = DirectionalLight::DEFAULT_SHADOW_NORMAL_BIAS;
    }
}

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
    let enabled = s.overlay.physics && s.overlay.layer(Id::BodyAxes);
    if let Ok(mut visibility) = mounted.single_mut() {
        visibility.set_if_neq(if enabled {
            Visibility::Inherited
        } else {
            Visibility::Hidden
        });
        return;
    }
    if !enabled {
        return;
    }
    let Ok(owner) = subject.single() else {
        return;
    };
    let item = &c.entities[s.entity];
    let length = item.preview.distance.unwrap_or(9.) * 0.32;
    let mesh = meshes.add(Cuboid::new(length, length * 0.012, length * 0.012));
    let align = Quat::from_rotation_y(-item.link_yaw());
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

fn preview(choice: SkyChoice, seconds: f64) -> Option<Lighting> {
    let mode = if choice.needs_observer {
        sky_choice(Id::Sky.widget().initial_value)?
    } else {
        choice
    };
    Lighting::evaluate(mode.preset, seconds, 0., [0.; 3], [0.; 4])
}

pub(super) fn update(
    s: Res<Picker>,
    catalog: Res<Catalog>,
    runtime: Res<super::live::Runtime>,
    earth: Res<rumoca_lab_bevy::earth::EarthView>,
    mut sky: ResMut<ClearColor>,
    mut ambient: ResMut<GlobalAmbientLight>,
    mut sun: Query<(&mut DirectionalLight, &mut Transform)>,
    mut water: ResMut<Assets<OceanWaterMaterial>>,
    mut shadows: ResMut<bevy::light::DirectionalLightShadowMap>,
    mut msaa: Query<&mut Msaa, With<super::SimulationCamera>>,
) {
    let settings = &s.overlay.preferences;
    let Some(choice) = sky_choice(settings.value(Id::Sky)) else {
        return;
    };
    if s.screen == Screen::Running {
        let wind = if earth.frame[1].w > 0. {
            Vec2::new(earth.frame[6].y, earth.frame[6].z)
        } else {
            Vec2::X * settings.value(Id::Wind).parse::<f32>().unwrap_or(5.)
        };
        for (_, material) in water.iter_mut() {
            material.set_weather(wind, runtime.time as f32);
            material.set_surface(runtime.surface.as_ref());
        }
    }
    if s.screen != Screen::Running || (!s.is_changed() && (!choice.animated || s.paused)) {
        return;
    }
    let (sun_enu, power) = if earth.frame[1].w > 0. {
        (earth.frame[1].truncate(), earth.frame[62].truncate())
    } else {
        let Some(light) = preview(choice, runtime.time) else {
            return;
        };
        let out = light.0.map(|v| v as f32);
        (Vec3::from_slice(&out), Vec3::from_slice(&out[8..]))
    };
    let light = Vec3::new(sun_enu.x, sun_enu.z, -sun_enu.y);
    let style = SkyStyle::sample(light.y, power.z, earth.frame[6].x);
    let color = |[r, g, b]: [f32; 3]| Color::srgb(r, g, b);
    sky.0 = color(style.backdrop);
    ambient.brightness = ambient_brightness(power.y);
    let quality = graphics_choice(settings.value(Id::Quality)).expect("validated graphics preset");
    let span = catalog
        .worlds
        .get(s.world)
        .and_then(|world| world.preview.shadows.as_ref())
        .map(|coverage| coverage.span);
    for (mut lamp, mut position) in &mut sun {
        fit_sun(&mut lamp, span, quality.shadow, light.y);
        lamp.illuminance = key_lux(power.x);
        lamp.color = color(style.lamp);
        *position = Transform::from_translation(light).looking_at(Vec3::ZERO, Vec3::Y);
    }
    for (_, material) in water.iter_mut() {
        material.set_sun(light, style.daylight);
    }
    if quality.shadow > 0 && shadows.size != quality.shadow {
        shadows.size = quality.shadow;
    }
    for mut level in &mut msaa {
        level.set_if_neq(if quality.multisample {
            Msaa::Sample4
        } else {
            Msaa::Off
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn near_cascade_resolves_skid_contact_and_retains_the_distant_scene() {
        let cascades = sun_cascades();
        let [near, mid, far] = cascades.bounds[..] else {
            panic!("expected a contact, street and distance cascade");
        };
        assert_eq!(near, 6.);
        assert!(near < mid && mid < far);
        assert!((far - 128.).abs() < 1e-4);
        let mut lamp = DirectionalLight::default();
        fit_sun(&mut lamp, Some(350.), 2048, 0.75);
        // A 48 degree vertical field at 16:9 has a diagonal below twice the
        // view distance. Include Bevy's normal offset in texel diagonals.
        let texel = 2. * near / 2048.;
        let normal = lamp.shadow_normal_bias * std::f32::consts::SQRT_2 * texel;
        assert!(lamp.shadow_depth_bias > 0.);
        assert!(normal + lamp.shadow_depth_bias < 0.020);
    }

    #[test]
    fn survey_sun_offsets_follow_resolution_and_reset_on_world_change() {
        let mut lamp = DirectionalLight::default();
        fit_sun(&mut lamp, Some(350.), 2048, 0.75);
        assert!(lamp.shadow_maps_enabled);
        let depth = lamp.shadow_depth_bias;
        let normal = lamp.shadow_normal_bias;
        assert!((normal * std::f32::consts::SQRT_2 - 2.475).abs() < 1e-5);
        fit_sun(&mut lamp, Some(350.), 4096, 0.75);
        assert_eq!(lamp.shadow_normal_bias, normal);
        assert_eq!(lamp.shadow_depth_bias, depth * 0.5);
        fit_sun(&mut lamp, Some(350.), 2048, -0.2);
        assert!(!lamp.shadow_maps_enabled);
        fit_sun(&mut lamp, Some(350.), 0, 0.5);
        assert!(!lamp.shadow_maps_enabled);
        fit_sun(&mut lamp, Some(0.), 2048, 0.5);
        assert!(!lamp.shadow_maps_enabled);
        fit_sun(&mut lamp, None, 2048, 0.5);
        assert!(lamp.shadow_maps_enabled);
        assert_eq!(
            lamp.shadow_normal_bias,
            DirectionalLight::DEFAULT_SHADOW_NORMAL_BIAS
        );
        assert_eq!(lamp.shadow_depth_bias, depth);
        fit_sun(&mut lamp, None, 0, 0.5);
        assert!(!lamp.shadow_maps_enabled);
    }

    #[test]
    fn previews_use_the_simulation_clock_and_wait_for_an_observer_in_utc_mode() {
        let seconds = 240. * std::f64::consts::FRAC_PI_2;
        let light = |name| preview(sky_choice(name).unwrap(), seconds).unwrap().0;
        assert_eq!(light("clock"), light("day"));
        let cycle = light("cycle");
        assert!(cycle[0].abs() < 1e-12);
        assert!((cycle[2] - 0.9524241471993242).abs() < 1e-12);
        let night = light("night");
        let moon = light("moonlit");
        assert_eq!(night[7], 0.);
        assert_eq!(moon[7], -moon[2]);
        assert_eq!(moon[8], 0.12 * moon[7]);
        assert!(night[9] < moon[9]);
    }
}
