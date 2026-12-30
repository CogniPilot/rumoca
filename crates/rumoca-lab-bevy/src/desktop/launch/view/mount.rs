//! Bind catalog frames to the shared camera tracking and lens projections.
use super::super::catalog::Camera;
use super::{Look, Mount, aim, framing, lens, tracking};
use bevy::prelude::*;

impl Look {
    pub(in super::super) fn seated(&self) -> bool {
        matches!(self.view, Mount::Onboard(Some(_)))
    }

    pub(in super::super) fn fixed(&self) -> bool {
        self.view.fixed()
    }

    pub(in super::super) fn onboard(&self) -> bool {
        self.view.onboard()
    }

    pub(in super::super) fn pair(&self) -> bool {
        self.view == Mount::Pair
    }

    pub(super) fn field(&mut self, fov: f32, aspect: f32) -> f32 {
        if self.orbit() || self.zoom == 1. {
            return fov;
        }
        let lens = lens::project(fov, aspect, self.zoom, 0., 1.);
        self.zoom = lens.level;
        lens.vertical
    }

    pub(super) fn orbit(&self) -> bool {
        !self.onboard() && !self.fixed()
    }
}

pub(super) fn tracked_pose(
    camera: Option<&Camera>,
    height: f32,
    root: Transform,
    yaw: f32,
    pitch: f32,
) -> Transform {
    let view = camera.map(|c| &c.view);
    let [ax, ay, az] = if view.is_some_and(|v| v.anchor == "world") {
        [0.; 3]
    } else {
        root.translation.to_array()
    };
    let [qx, qy, qz, qw] = if view.is_some_and(|v| v.frame == "world") {
        Quat::IDENTITY
    } else {
        root.rotation
    }
    .to_array();
    let [x, y, z] =
        rumoca_adapter_bevy::enu_vector(view.map_or([0., 0., height], |v| v.offset)).to_array();
    let [fx, fy, fz] =
        rumoca_adapter_bevy::enu_vector(view.map_or([1., 0., 0.], |v| v.forward)).to_array();
    let [ux, uy, uz] =
        rumoca_adapter_bevy::enu_vector(view.map_or([0., 0., 1.], |v| v.up)).to_array();
    let row = tracking::project(
        ax, ay, az, qx, qy, qz, qw, 0., x, y, z, fx, fy, fz, ux, uy, uz,
    );
    let origin = Vec3::new(row.ox, row.oy, row.oz);
    let direction = if camera.and_then(|c| c.target.as_deref()) == Some("subject") {
        root.translation - origin
    } else {
        Vec3::new(row.fx, row.fy, row.fz)
    };
    let up = Vec3::new(row.ux, row.uy, row.uz);
    let mut pose = Transform::from_translation(origin).looking_to(direction, up);
    if yaw != 0. || pitch != 0. {
        let [qx, qy, qz, qw] = pose.rotation.to_array();
        let q = aim::project(qx, qy, qz, qw, up.x, up.y, up.z, yaw, pitch);
        pose.rotation = Quat::from_xyzw(q.x, q.y, q.z, q.w);
    }
    pose
}

impl Camera {
    #[cfg(test)]
    pub(super) fn pose(&self, root: Transform, yaw: f32, pitch: f32) -> Transform {
        tracked_pose(Some(self), 0., root, yaw, pitch)
    }

    pub(super) fn field(&self, aspect: f32, eye: Vec3, subject: Option<&Transform>) -> f32 {
        let fov = self.view.fov_degrees;
        if self.target.as_deref() != Some("subject") {
            return fov;
        }
        let (Some(height), Some(body)) = (self.framing_height, subject) else {
            return fov;
        };
        framing::project(
            fov,
            aspect,
            0.,
            height,
            eye.distance(body.translation),
            self.near.unwrap_or_default(),
        )
        .vertical
    }
}
