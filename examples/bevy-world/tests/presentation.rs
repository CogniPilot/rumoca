use bevy::prelude::*;
use rumoca_bevy_world::{
    AGIBOT_PRESENTATION, AudioEmitter, CameraView, EntityPose, Presentation, SimulationEntity,
    UiAction, apply_frame, mount_presentation,
};
use std::collections::BTreeMap;

#[derive(serde::Deserialize)]
struct ReplayPose {
    row: [f64; 9],
    translation: [f32; 3],
    forward: [f32; 3],
}

#[test]
fn shared_enu_replay_matches_the_browser_scene() {
    let replay: Vec<ReplayPose> = serde_json::from_str(include_str!("render-replay.json")).unwrap();
    let mut world = World::new();
    for frame in replay {
        let pose = EntityPose::from_enu_row(frame.row[0], frame.row[1], &frame.row[2..]).unwrap();
        apply_frame(&mut world, &[pose]).unwrap();
        let mut query = world.query::<(&SimulationEntity, &Transform)>();
        let (entity, transform) = query.single(&world).unwrap();
        assert_eq!(f64::from(entity.id), frame.row[0]);
        assert_eq!(f64::from(entity.mesh), frame.row[1]);
        assert!(
            transform
                .translation
                .distance(Vec3::from_array(frame.translation))
                < 1e-6
        );
        assert!((transform.rotation * Vec3::X).distance(Vec3::from_array(frame.forward)) < 1e-6);
    }
    assert!(EntityPose::from_enu_row(1.5, 2.0, &[0.0; 7]).is_err());
    assert!(EntityPose::from_enu_row(1.0, 2.0, &[0.0; 6]).is_err());
}

fn pose(id: u32, x: f64) -> EntityPose {
    EntityPose {
        id,
        mesh: 2,
        position: [x, 8.0, 9.0],
        quaternion: [1.0, 0.0, 0.0, 0.0],
    }
}

#[test]
fn published_model_poses_update_stable_bevy_entities() {
    let mut world = World::new();
    apply_frame(&mut world, &[pose(1, 2.0), pose(2, 3.0)]).unwrap();
    let mut query = world.query::<(Entity, &SimulationEntity, &Transform)>();
    let (entity, _, initial) = query
        .iter(&world)
        .find(|(_, view, _)| view.id == 1)
        .unwrap();
    assert_eq!(initial.translation, Vec3::new(2.0, 9.0, -8.0));

    apply_frame(&mut world, &[pose(1, 4.0), pose(3, 1.0)]).unwrap();
    assert_eq!(world.get::<Transform>(entity).unwrap().translation.x, 4.0);
    assert!(query.iter(&world).all(|(_, view, _)| view.id != 2));
    assert!(apply_frame(&mut world, &[pose(1, 7.0), pose(1, 8.0)]).is_err());
    assert_eq!(world.get::<Transform>(entity).unwrap().translation.x, 4.0);
}

#[test]
fn agibot_manifest_mounts_cameras_audio_and_actions_in_bevy() {
    let presentation: Presentation = serde_json::from_str(AGIBOT_PRESENTATION).unwrap();
    let mut world = World::new();
    let eye = Transform::from_xyz(0.0, 1.6, 0.0);
    let anchors = BTreeMap::from([
        ("root", Transform::IDENTITY),
        ("pelvis", Transform::from_xyz(0.0, 1.0, 0.0)),
        ("eye", eye),
    ]);
    mount_presentation(&mut world, &presentation, &anchors).unwrap();

    let mut views = world.query::<(&CameraView, &Camera, &Transform)>();
    let (_, orbit, orbit_pose) = views
        .iter(&world)
        .find(|(view, _, _)| view.id == "agibot")
        .unwrap();
    assert!(orbit.is_active && orbit_pose.translation.x < 0.0);
    let (_, fpv, fpv_pose) = views
        .iter(&world)
        .find(|(view, _, _)| view.id == "agibot-fpv")
        .unwrap();
    assert!(!fpv.is_active);
    assert_eq!(fpv_pose.translation, eye.translation);
    assert!(fpv_pose.forward().dot(Vec3::X) > 0.99999);
    let mut emitters = world.query::<&AudioEmitter>();
    let servo = emitters.single(&world).unwrap();
    assert!(servo.spatial);
    assert_eq!(servo.clip, "agibot-servo-loop.wav");
    let mut actions = world.query::<&UiAction>();
    assert!(
        actions
            .iter(&world)
            .any(|action| action.id == "cycleCamera" && action.keys[0] == "KeyV")
    );
}
