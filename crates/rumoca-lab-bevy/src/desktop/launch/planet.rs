//! Project a site-centred orbit onto the Modelica Earth material.
use super::{
    Catalog, Picker, Screen,
    view::{Look, camera},
    weather,
};
use bevy::{
    asset::{RenderAssetUsages, uuid_handle},
    image::{
        CompressedImageFormats, ImageAddressMode, ImageSampler, ImageSamplerDescriptor, ImageType,
    },
    input::mouse::AccumulatedMouseMotion,
    math::DVec3,
    prelude::*,
    render::render_resource::AsBindGroup,
    shader::{Shader, ShaderRef},
};
use rumoca_lab_bevy::earth::EarthView;

camera!(
    world_zoom,
    f64,
    [distance, home],
    [
        localDistance,
        maximum,
        regional,
        opacity,
        earthRadius,
        polar,
        dragScale
    ]
);
camera!(
    world_focus,
    f32,
    [east, north, up],
    [bearing, tilt, heading]
);
camera!(
    world_orbit,
    f32,
    [distance, bearing, tilt],
    [east, north, up]
);
camera!(
    world_lens,
    f32,
    [fov, distance, aspect],
    [horizontal, vertical]
);
camera!(
    world_frame,
    f64,
    [latitude, longitude],
    [ex, ey, nx, ny, nz, ux, uy, uz, ox, oy, oz]
);
camera!(
    world_eye,
    f64,
    [ox, oy, oz, dx, dy, dz],
    [x, y, z, squaredOffset]
);
camera!(
    geo_site,
    f64,
    [latitudeDeg, longitudeDeg, north, east, dragged],
    [latitude, longitude]
);
camera!(geo_axis, f64, [a, b, c, x, y, z], [component]);
camera!(
    shell_offsets,
    f64,
    [radius, base, top],
    [atmosphereOffset, cloudBaseOffset, cloudTopOffset]
);

pub(super) fn zoom(distance: f32) -> world_zoom::Output {
    world_zoom::project(distance.into(), 1.)
}

const SHADER: Handle<Shader> = uuid_handle!("8e49fa1e-8dd2-411a-bb2e-599471339ada");

pub fn available(model: &str) -> bool {
    weather::sites()
        .get(model)
        .is_some_and(|site| site.orbital_zoom)
}

#[derive(Asset, TypePath, Clone, AsBindGroup)]
struct Planet {
    #[uniform(0)]
    frame: [Vec4; 7],
    #[texture(1)]
    #[sampler(2)]
    surface: Handle<Image>,
    #[texture(3)]
    clouds: Handle<Image>,
}

impl UiMaterial for Planet {
    fn fragment_shader() -> ShaderRef {
        SHADER.clone().into()
    }
}

const SURFACE: &[u8] =
    include_bytes!("../../../../../packages/lab/viewer/assets/planet/earth-july.webp");
const CLOUDS: &[u8] =
    include_bytes!("../../../../../packages/lab/viewer/assets/planet/clouds.webp");

fn texture(data: &[u8], srgb: bool) -> Image {
    Image::from_buffer(
        data,
        ImageType::Extension("webp"),
        CompressedImageFormats::NONE,
        srgb,
        ImageSampler::Descriptor(ImageSamplerDescriptor {
            address_mode_u: ImageAddressMode::Repeat,
            ..ImageSamplerDescriptor::linear()
        }),
        RenderAssetUsages::RENDER_WORLD,
    )
    .expect("packaged NASA imagery")
}

fn mount(
    commands: &mut Commands,
    images: &mut Assets<Image>,
    materials: &mut Assets<Planet>,
    frame: [Vec4; 7],
) {
    let material = Planet {
        frame,
        surface: images.add(texture(SURFACE, true)),
        clouds: images.add(texture(CLOUDS, false)),
    };
    commands.spawn((
        Node {
            position_type: PositionType::Absolute,
            width: percent(100.),
            height: percent(100.),
            ..default()
        },
        GlobalZIndex(-1),
        Pickable::IGNORE,
        MaterialNode(materials.add(material)),
    ));
}

struct Tangent {
    origin: DVec3,
    east: DVec3,
    north: DVec3,
    up: DVec3,
}

impl Tangent {
    fn from_site(latitude: f64, longitude: f64, drag: Option<Vec2>) -> Self {
        let offset = drag.unwrap_or_default();
        let site = geo_site::project(
            latitude,
            longitude,
            offset.y.into(),
            offset.x.into(),
            f64::from(drag.is_some()),
        );
        Self::new(site.latitude, site.longitude)
    }

    fn new(latitude: f64, longitude: f64) -> Self {
        let frame = world_frame::project(latitude, longitude);
        Self {
            origin: DVec3::new(frame.ox, frame.oy, frame.oz),
            east: DVec3::new(frame.ex, frame.ey, 0.),
            north: DVec3::new(frame.nx, frame.ny, frame.nz),
            up: DVec3::new(frame.ux, frame.uy, frame.uz),
        }
    }

    fn enu(&self, point: Vec3) -> DVec3 {
        let p = point.as_dvec3();
        DVec3::from_array([0, 1, 2].map(|i| {
            geo_axis::project(self.east[i], self.north[i], self.up[i], p.x, p.y, p.z).component
        }))
    }
}

fn project(
    here: &Tangent,
    target: &Tangent,
    distance: f32,
    camera: &Transform,
    lens: &PerspectiveProjection,
    sky: &EarthView,
) -> [Vec4; 7] {
    let to_enu = |v: Vec3| Vec3::new(v.x, -v.z, v.y);
    let back = to_enu(*camera.back());
    let world = zoom(distance);
    let focus = to_enu(camera.translation) - back * world.localDistance as f32;
    let target_angles = world_focus::project(back.x, back.y, back.z);
    let boom = world_orbit::project(distance, target_angles.bearing, target_angles.tilt);
    let offset = Vec3::new(boom.east, boom.north, boom.up);
    let away = offset.normalize();
    let right = Vec3::Z.cross(away).normalize();
    let up = away.cross(right);
    let origin = target.origin;
    let delta = target.enu(focus + offset);
    let eye = world_eye::project(origin.x, origin.y, origin.z, delta.x, delta.y, delta.z);
    let field = world_lens::project(lens.fov.to_degrees(), distance, lens.aspect_ratio);
    let base = sky.frame[4].x;
    let top = sky.frame[4].y;
    let shells = shell_offsets::project(world.earthRadius, base.into(), top.into());
    [
        Vec4::new(
            eye.x as f32,
            eye.y as f32,
            eye.z as f32,
            eye.squaredOffset as f32,
        ),
        target.enu(right * field.horizontal).as_vec3().extend(0.),
        target.enu(up * field.vertical).as_vec3().extend(0.),
        target.enu(-away).as_vec3().extend(world.opacity as f32),
        here.enu(sky.frame[1].truncate())
            .as_vec3()
            .extend(world.earthRadius as f32),
        Vec4::new(
            world.polar as f32,
            shells.atmosphereOffset as f32,
            shells.cloudBaseOffset as f32,
            shells.cloudTopOffset as f32,
        ),
        Vec4::new(base, top, sky.frame[3].w, f32::from(sky.frame[3].x > 0.)),
    ]
}

#[derive(Default)]
struct Navigation {
    offset: Vec2,
    prior: Option<usize>,
}

fn draw(
    mut commands: Commands,
    mut images: ResMut<Assets<Image>>,
    mut materials: ResMut<Assets<Planet>>,
    mut layers: Query<(&MaterialNode<Planet>, &mut Visibility)>,
    camera: Single<(&Projection, &Transform), With<super::SimulationCamera>>,
    sky: Res<EarthView>,
    look: Res<Look>,
    picker: Res<Picker>,
    catalog: Res<Catalog>,
    pad: Res<super::pad::Pad>,
    buttons: Res<ButtonInput<MouseButton>>,
    motion: Res<AccumulatedMouseMotion>,
    mut nav: Local<Navigation>,
) {
    let world = zoom(look.distance);
    let site = weather::sites().get(&catalog.worlds[picker.world].model);
    let Some(site) =
        site.filter(|s| s.orbital_zoom && picker.screen == Screen::Running && world.opacity > 0.)
    else {
        nav.offset = Vec2::ZERO;
        for (_, mut visible) in &mut layers {
            *visible = Visibility::Hidden;
        }
        return;
    };
    let Projection::Perspective(lens) = camera.0 else {
        return;
    };
    if nav.prior != Some(picker.world) || world.regional == 0. {
        nav.offset = Vec2::ZERO;
        nav.prior = Some(picker.world);
    } else if !pad.active() && buttons.pressed(MouseButton::Left) {
        nav.offset -= motion.delta * world.dragScale as f32;
    }
    let frame = project(
        &Tangent::from_site(site.latitude, site.longitude, None),
        &Tangent::from_site(site.latitude, site.longitude, Some(nav.offset)),
        look.distance,
        camera.1,
        lens,
        &sky,
    );
    let Ok((node, mut visible)) = layers.single_mut() else {
        mount(&mut commands, &mut images, &mut materials, frame);
        return;
    };
    *visible = Visibility::Inherited;
    if let Some(mut material) = materials.get_mut(&node.0) {
        material.frame = frame;
    }
}

pub fn register(app: &mut App) {
    let source = include_str!(concat!(
        env!("OUT_DIR"),
        "/packages/lab/generated/shaders/planet.wesl"
    ));
    let shader = Shader::from_wesl(source, "embedded://rumoca_lab_bevy/planet.wesl");
    app.world_mut()
        .resource_mut::<Assets<Shader>>()
        .insert(&SHADER, shader)
        .expect("orbital display shader");
    app.add_plugins(UiMaterialPlugin::<Planet>::default())
        .add_systems(Update, draw.after(weather::update));
}

#[cfg(test)]
mod tests {
    use super::*;
    use bevy::image::ImageFilterMode;

    #[test]
    fn globe_maps_filter_across_the_antimeridian_and_clamp_at_the_poles() {
        for (data, srgb) in [(SURFACE, true), (CLOUDS, false)] {
            let map = texture(data, srgb);
            assert_eq!(map.texture_descriptor.format.is_srgb(), srgb);
            let ImageSampler::Descriptor(sampler) = map.sampler else {
                panic!("globe maps require an explicit sampler");
            };
            assert_eq!(sampler.address_mode_u, ImageAddressMode::Repeat);
            assert_eq!(sampler.address_mode_v, ImageAddressMode::ClampToEdge);
            assert_eq!(sampler.min_filter, ImageFilterMode::Linear);
            assert_eq!(sampler.mag_filter, ImageFilterMode::Linear);
        }
    }

    #[test]
    fn drag_limits_do_not_move_the_polar_home_site() {
        let pole = Tangent::from_site(90., 0., None);
        assert!((pole.up - DVec3::Z).length() < 1e-12);
        let dragged = Tangent::from_site(90., 0., Some(Vec2::Y));
        assert!((dragged.up - Tangent::new(1.57, 0.).up).length() < 1e-12);
        let equator = Tangent::from_site(0., 0., None);
        assert_eq!(equator.enu(Vec3::new(1., 2., 3.)), DVec3::new(3., 1., 2.));
    }

    #[test]
    fn local_orbit_and_globe_overlap_until_the_transition_is_complete() {
        assert_eq!(zoom(1525.).opacity, 0.5);
        assert_eq!(zoom(250_000.).localDistance, 2400.);
        assert_eq!(zoom(249_999.).regional, 0.);
        assert_eq!(zoom(250_000.).regional, 1.);
        assert_eq!(zoom(0.).maximum, 384_400_000.);
    }

    #[test]
    fn orbital_projection_looks_down_at_the_world_without_losing_altitude() {
        let site = &weather::sites()["RumPakStd.Worlds.Ocean.World"];
        assert!(site.orbital_zoom);
        let origin = Tangent::from_site(site.latitude, site.longitude, None);
        let mut view = EarthView::default();
        view.frame[4] = Vec4::new(1050., 2300., 0., 0.);
        for (distance, opacity) in [(650_f32, 0.), (2400., 1.), (384_400_000., 1.)] {
            let camera = Transform::from_xyz(0., 0., zoom(distance).localDistance as f32);
            let frame = project(
                &origin,
                &origin,
                distance,
                &camera,
                &PerspectiveProjection::default(),
                &view,
            );
            assert_eq!(frame[3].w, opacity);
            assert!(frame.iter().all(|v| v.is_finite()));
            let hit = frame[0].truncate()
                + frame[3].truncate() * (distance / zoom(distance).earthRadius as f32);
            assert!((hit - origin.origin.as_vec3()).length() < 1.0e-5);
        }
    }
}
