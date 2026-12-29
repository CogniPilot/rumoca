//! One throttled offscreen camera supplies both display layers directly on the GPU.
use super::{Instruments, draw, texture};
use bevy::{camera::RenderTarget, prelude::*, render::view::Tonemapping};
use rumoca_lab::deck::{CAMERA, display_camera};

#[derive(Component)]
pub(super) struct Sensor(pub Handle<Image>);

#[derive(Default)]
pub(super) struct CameraFeed {
    pub(super) view: Option<Transform>,
    last: Option<f64>,
}

pub(super) fn register(app: &mut App) {
    app.add_systems(Startup, create).add_systems(
        PostUpdate,
        capture.after(draw).before(TransformSystems::Propagate),
    );
}

fn create(mut commands: Commands, mut images: ResMut<Assets<Image>>) {
    let handle = images.add(texture::target([CAMERA.pixels as usize; 2]));
    commands.spawn((
        Sensor(handle.clone()),
        Camera3d::default(),
        bevy::core_pipeline::prepass::DepthPrepass,
        Camera {
            order: -1,
            is_active: false,
            ..default()
        },
        RenderTarget::Image(handle.into()),
        Projection::Perspective(PerspectiveProjection {
            aspect_ratio: 1.,
            fov: CAMERA.fov.to_radians(),
            near: CAMERA.nearPlane,
            far: CAMERA.farPlane,
            ..default()
        }),
        Tonemapping::AcesFitted,
        Msaa::Off,
    ));
}

fn capture(
    instruments: Res<Instruments>,
    sensor: Single<(&mut Transform, &mut Camera), With<Sensor>>,
) {
    let (mut transform, mut camera) = sensor.into_inner();
    camera.is_active = instruments.feed.view.is_some();
    if let Some(view) = instruments.feed.view {
        *transform = view;
    }
}

impl CameraFeed {
    pub(super) fn mount(&mut self, body: Transform, now: f64, low: bool) {
        let Ok(sample) = display_camera(
            now,
            self.last.unwrap_or_default(),
            self.last.is_none(),
            low,
            CAMERA.periodMs.into(),
            CAMERA.slowPeriodMs.into(),
            CAMERA.depression.into(),
        ) else {
            return;
        };
        let [due, yaw, pitch] = sample[..] else {
            return;
        };
        if due <= 0. {
            return;
        }
        let eye = body.translation + body.rotation * Vec3::X * CAMERA.forward;
        let sensor =
            body.rotation * Quat::from_rotation_y(yaw as f32) * Quat::from_rotation_x(pitch as f32);
        self.view = Some(Transform::from_translation(eye).with_rotation(sensor));
        self.last = Some(now);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn follows_model_axes_and_capture_periods() {
        let mut feed = CameraFeed::default();
        let body = Transform::default();
        feed.mount(body, 0., false);
        let view = feed.view.take().unwrap();
        assert!((view.translation - Vec3::X * CAMERA.forward).length() < 1e-4);
        assert!(view.forward().x > 0.99 && view.forward().y < 0.);
        let period = f64::from(CAMERA.periodMs);
        feed.mount(body, period - 1., false);
        assert!(feed.view.is_none());
        feed.mount(body, period, true);
        assert!(feed.view.is_none());
        feed.mount(body, period, false);
        assert!(feed.view.is_some());
    }
}
