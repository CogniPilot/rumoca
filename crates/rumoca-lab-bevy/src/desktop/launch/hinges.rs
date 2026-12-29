//! Scalar-driven secondary joints in a glTF body, relative to the authored rest pose.
use super::{live::Runtime, view::Subject};
use bevy::{gltf::GltfExtras, prelude::*};
use serde::Deserialize;

#[derive(Deserialize)]
struct Extras {
    #[serde(rename = "rumocaHinge")]
    hinge: Hinge,
}

#[derive(Deserialize)]
struct Hinge {
    signal: String,
    angle: f32,
    axis: [f32; 3],
}

#[derive(Component)]
pub(super) struct Driven {
    signal: String,
    axis: Vec3,
    radians: f32,
    rest: Quat,
}

impl Driven {
    fn parse(text: &str, rest: Quat) -> Option<Self> {
        let Extras { hinge } = serde_json::from_str(text).ok()?;
        let axis = Vec3::from_array(hinge.axis);
        if hinge.signal.is_empty() || !hinge.angle.is_finite() || axis.length_squared() < 1e-12 {
            return None;
        }
        Some(Self {
            signal: hinge.signal,
            axis: axis.try_normalize()?,
            radians: hinge.angle,
            rest,
        })
    }

    fn rotation(&self, value: f32) -> Quat {
        self.rest * Quat::from_axis_angle(self.axis, value * self.radians)
    }
}

pub(super) fn bind(
    mut commands: Commands,
    joints: Query<(Entity, &GltfExtras, &Transform), Added<GltfExtras>>,
    parents: Query<&ChildOf>,
    subjects: Query<(), With<Subject>>,
) {
    for (entity, extras, transform) in &joints {
        if let Some(driven) = Driven::parse(&extras.value, transform.rotation)
            && parents.iter_ancestors(entity).any(|e| subjects.contains(e))
        {
            commands.entity(entity).insert(driven);
        }
    }
}

pub(super) fn pose(runtime: Res<Runtime>, mut joints: Query<(&Driven, &mut Transform)>) {
    let mut last = None;
    for (joint, mut local) in &mut joints {
        if !matches!(last, Some((name, _)) if name == joint.signal.as_str()) {
            last = Some((joint.signal.as_str(), runtime.read(&joint.signal)));
        }
        if let Some((_, Some(value))) = last {
            let rotation = joint.rotation(value);
            if local.rotation != rotation {
                local.rotation = rotation;
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn imported_hinges_use_the_node_frame_and_ignore_unrelated_extras() {
        let rest = Quat::from_rotation_x(0.4);
        let joint = Driven::parse(
            r#"{"rumocaHinge":{"signal":"travel","axis":[0,-2,0],"angle":0.5}}"#,
            rest,
        )
        .unwrap();
        assert_eq!(joint.signal, "travel");
        assert_eq!(joint.rotation(0.), rest);
        assert_eq!(joint.rotation(0.5), rest * Quat::from_rotation_y(-0.25));
        assert!(Driven::parse(r#"{"x":1}"#, rest).is_none());
        assert!(
            Driven::parse(
                r#"{"rumocaHinge":{"signal":"x","axis":[0,0,0],"angle":0.5}}"#,
                rest,
            )
            .is_none()
        );
    }
}
