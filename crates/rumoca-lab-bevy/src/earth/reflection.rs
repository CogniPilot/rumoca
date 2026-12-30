//! Render the shared Earth sky into a linear, cylindrical image for the water pass.
use super::{EarthMaterial, Sky};
use crate::ocean_water::{OceanWaterMaterial, Water};
use bevy::{
    camera::{Hdr, RenderTarget, visibility::RenderLayers},
    core_pipeline::prepass::DepthPrepass,
    image::{ImageAddressMode, ImageSampler, ImageSamplerDescriptor},
    light::{NotShadowCaster, NotShadowReceiver},
    prelude::*,
    render::{
        ExtractSchedule, MainWorld, RenderApp,
        render_resource::{PipelineCache, TextureFormat},
        view::{DebandDither, Tonemapping},
    },
};
use rumoca_lab::earth::{reflection_capture, reflection_key};

// An image from a frame that was still compiling pipelines can be empty even
// when the simulation clock is already paused at the requested timestamp.
#[derive(Resource, Default)]
struct Ready(bool);

pub(super) fn register(app: &mut App) {
    app.init_resource::<Ready>();
    if let Some(render) = app.get_sub_app_mut(RenderApp) {
        render.add_systems(ExtractSchedule, pipeline_status);
    }
    app.add_systems(
        PostUpdate,
        capture
            .run_if(resource_exists::<Assets<OceanWaterMaterial>>)
            .after(super::update)
            .before(TransformSystems::Propagate),
    );
}

fn pipeline_status(mut main: ResMut<MainWorld>, cache: Res<PipelineCache>) {
    main.resource_mut::<Ready>().0 = cache.waiting_pipelines().next().is_none();
}

#[derive(Component)]
struct Capture {
    image: Handle<Image>,
    material: Handle<EarthMaterial>,
    last: Option<f64>,
    key: [f64; 8],
}

pub(super) fn mount(
    commands: &mut Commands,
    images: &mut Assets<Image>,
    materials: &mut Assets<EarthMaterial>,
    sky: &EarthMaterial,
    cube: Handle<Mesh>,
) {
    let [_, width, height] = reflection_capture(0., None, 0., false);
    let mut target = Image::new_target_texture(
        width as u32,
        height as u32,
        TextureFormat::Rgba16Float,
        None,
    );
    target.sampler = ImageSampler::Descriptor(ImageSamplerDescriptor {
        address_mode_u: ImageAddressMode::Repeat,
        ..ImageSamplerDescriptor::linear()
    });
    let image = images.add(target);
    let material = materials.add(EarthMaterial {
        reflection_pass: 1,
        ..sky.clone()
    });
    let layer = RenderLayers::layer(30);
    commands.spawn((
        Mesh3d(cube),
        MeshMaterial3d(material.clone()),
        NotShadowCaster,
        NotShadowReceiver,
        layer.clone(),
    ));
    commands.spawn((
        Capture {
            image: image.clone(),
            material,
            last: None,
            key: [0.; 8],
        },
        Camera3d::default(),
        Camera {
            is_active: false,
            order: -2,
            clear_color: ClearColorConfig::Custom(Color::NONE),
            ..default()
        },
        RenderTarget::Image(image.into()),
        layer,
        DepthPrepass,
        Hdr,
        Tonemapping::None,
        DebandDither::Disabled,
        Msaa::Off,
    ));
}

type Surface<'a> = (
    &'a Water,
    &'a Visibility,
    &'a MeshMaterial3d<OceanWaterMaterial>,
);

fn capture(
    ready: Res<Ready>,
    pass: Single<(&mut Capture, &mut Camera)>,
    source: Single<&MeshMaterial3d<EarthMaterial>, With<Sky>>,
    surfaces: Query<Surface>,
    mut skies: ResMut<Assets<EarthMaterial>>,
    mut waters: ResMut<Assets<OceanWaterMaterial>>,
) {
    let (mut pass, mut camera) = pass.into_inner();
    camera.is_active = false;
    let Some(sky) = skies.get(&source.0) else {
        return;
    };
    let mut visible = false;
    for (kind, visibility, handle) in &surfaces {
        if !matches!(kind, Water::Surface) {
            continue;
        }
        let active = *visibility != Visibility::Hidden && sky.frame[1].w > 0.;
        visible |= active;
        let image = (active && ready.0).then_some(&pass.image);
        if waters
            .get(&handle.0)
            .is_some_and(|m| m.sky.as_ref() != image)
            && let Some(mut water) = waters.get_mut(&handle.0)
        {
            water.bind_sky(image.cloned());
        }
    }
    if !visible {
        pass.last = None;
        return;
    }
    let frame = &sky.frame;
    let now = f64::from(frame[60].w);
    let key = reflection_key(
        frame[1].truncate().to_array(),
        frame[3].to_array(),
        frame[6].x,
    );
    let [reuse, ..] = reflection_capture(now, pass.last, frame[3].w.into(), key == pass.key);
    if reuse > 0. && ready.0 {
        return;
    }
    let next = EarthMaterial {
        reflection_pass: 1,
        ..sky.clone()
    };
    if let Some(mut target) = skies.get_mut(&pass.material) {
        *target = next;
        pass.last = ready.0.then_some(now);
        pass.key = key;
        camera.is_active = true;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::earth::EarthView;

    fn draw(app: &mut App) -> bool {
        app.update();
        let world = app.world_mut();
        world
            .query_filtered::<&Camera, With<Capture>>()
            .single(world)
            .unwrap()
            .is_active
    }

    #[test]
    fn paused_start_retries_until_ready_and_hidden_water_drops_the_image() {
        let mut app = App::new();
        app.init_resource::<Assets<Image>>()
            .init_resource::<Assets<Mesh>>()
            .init_resource::<Assets<EarthMaterial>>()
            .init_resource::<Assets<OceanWaterMaterial>>()
            .init_resource::<EarthView>()
            .add_systems(Startup, super::super::prepare)
            .add_systems(PostUpdate, super::super::update);
        register(&mut app);
        let world = app.world_mut();
        let water = world
            .resource_mut::<Assets<OceanWaterMaterial>>()
            .add(OceanWaterMaterial::new(Vec3::Y, 1., 0., false));
        let surface = world
            .spawn((
                Water::Surface,
                MeshMaterial3d(water.clone()),
                Visibility::Visible,
            ))
            .id();
        let bound = |app: &App| {
            app.world()
                .resource::<Assets<OceanWaterMaterial>>()
                .get(&water)
                .unwrap()
                .sky
                .is_some()
        };
        assert!(!draw(&mut app));
        assert!(!bound(&app));
        app.world_mut().resource_mut::<EarthView>().frame[1] = Vec4::new(1., 0., 0., 1.);
        assert!(draw(&mut app));
        assert!(!bound(&app));
        assert!(draw(&mut app));
        app.world_mut().resource_mut::<Ready>().0 = true;
        assert!(draw(&mut app));
        assert!(bound(&app));
        assert!(!draw(&mut app));
        app.world_mut()
            .entity_mut(surface)
            .insert(Visibility::Hidden);
        assert!(!draw(&mut app));
        assert!(!bound(&app));
        app.world_mut()
            .entity_mut(surface)
            .insert(Visibility::Visible);
        assert!(draw(&mut app));
        assert!(bound(&app));
    }
}
