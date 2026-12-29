#![cfg(feature = "transform")]

use bevy_ecs::prelude::*;
use bevy_math::Vec3;
use bevy_transform::components::Transform;
use rumoca_adapter_bevy::{EntityPose, Error, SimulationEntity, apply_frame};

#[test]
fn spawning_a_mesh_binding_supplies_a_transform() {
    let mut world = World::new();
    let entity = world.spawn(SimulationEntity { id: 7, mesh: 0 }).id();
    assert_eq!(world.get::<Transform>(entity), Some(&Transform::IDENTITY));
}

#[test]
fn y_up_projection_is_separate_from_the_scalar_first_enu_observation() {
    let mut world = World::new();
    let local = world.spawn(Transform::from_xyz(2., 3., 4.)).id();
    let pose = EntityPose::from_enu_row(1., 0., &[1., 2., 3., 2., 0., 0., 2.]).unwrap();
    apply_frame(&mut world, std::slice::from_ref(&pose)).unwrap();
    let (raw, projected) = world
        .query::<(&EntityPose, &Transform)>()
        .single(&world)
        .unwrap();
    assert_eq!(*raw, pose);
    assert_eq!(projected.translation, Vec3::new(1., 3., -2.));
    assert!((projected.rotation * Vec3::X).abs_diff_eq(Vec3::NEG_Z, 1e-6));
    assert!((projected.rotation * Vec3::Y).abs_diff_eq(Vec3::Y, 1e-6));
    assert_eq!(
        world.get::<Transform>(local).unwrap().translation,
        Vec3::new(2., 3., 4.)
    );
}

#[test]
fn a_failed_display_conversion_rejects_the_whole_frame() {
    let mut world = World::new();
    let initial = EntityPose::from_enu_row(1., 0., &[1., 2., 3., 1., 0., 0., 0.]).unwrap();
    apply_frame(&mut world, std::slice::from_ref(&initial)).unwrap();
    let mut invalid = initial.clone();
    invalid.id = 2;
    invalid.position[0] = f64::MAX;
    let mut changed = initial.clone();
    changed.position[1] += 10.;
    assert_eq!(
        apply_frame(&mut world, &[changed, invalid]),
        Err(Error::InvalidPose(2))
    );
    assert_eq!(
        world.query::<&EntityPose>().single(&world).unwrap(),
        &initial
    );
}

#[cfg(feature = "camera")]
#[test]
fn mounting_validates_available_views_before_spawning_any_camera() {
    use bevy_camera::Camera;
    use rumoca_adapter_bevy::{CameraMode, CameraView, Presentation, mount_presentation};
    use std::collections::BTreeMap;

    let view = CameraView {
        id: "eyes".into(),
        label: "Eyes".into(),
        mode: CameraMode::FirstPerson,
        anchor: "head".into(),
        frame: "head".into(),
        forward: [1., 0., 0.],
        up: [0., 0., 1.],
        offset: [0., 0., 0.],
        orbit: None,
        fov_degrees: 60.,
    };
    let mut scene = Presentation {
        version: 1,
        cameras: vec![
            view.clone(),
            CameraView {
                fov_degrees: 0.,
                ..view
            },
        ],
        actions: vec![],
        audio: vec![],
    };
    let mut world = World::new();
    let anchors = BTreeMap::from([("head", Transform::from_xyz(0., 1.5, 0.))]);
    assert!(mount_presentation(&mut world, &scene, &anchors).is_err());
    assert!(world.query::<&Camera>().iter(&world).next().is_none());
    scene.cameras.pop();
    mount_presentation(&mut world, &scene, &anchors).unwrap();
    let (camera, transform) = world
        .query::<(&Camera, &Transform)>()
        .single(&world)
        .unwrap();
    assert!(camera.is_active);
    assert_eq!(transform.translation, Vec3::new(0., 1.5, 0.));
    assert!(transform.forward().dot(Vec3::X) > 0.99999);
}
