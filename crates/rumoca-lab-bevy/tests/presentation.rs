use bevy::prelude::*;
use rumoca_adapter_bevy::{CameraView, EntityPose, SimulationEntity, apply_frame};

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

#[cfg(feature = "camera")]
#[test]
fn agibot_manifest_mounts_cameras_audio_and_actions_in_bevy() {
    use rumoca_adapter_bevy::{AudioEmitter, Presentation, UiAction, mount_presentation};
    use std::collections::BTreeMap;
    const AGIBOT_PRESENTATION: &str = include_str!(
        "../../../modelica/packs/RumPakStd/Entities/AgibotA3Ultra/Resources/presentation.json"
    );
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

#[test]
fn follow_keeps_the_horizon_level_through_a_roll() {
    let f16: serde_json::Value = serde_json::from_str(include_str!(
        "../../../modelica/packs/RumPakStd/Entities/F16/model.json"
    ))
    .unwrap();
    let view: CameraView = serde_json::from_value(f16["cameras"][0].clone()).unwrap();
    for heading in [0.0, 0.8, -2.0] {
        let yaw = Quat::from_rotation_y(heading);
        let level = view
            .transform(Transform::IDENTITY, Transform::from_rotation(yaw))
            .unwrap();
        for i in 0..=16 {
            let roll = Quat::from_rotation_x(i as f32 * std::f32::consts::PI / 8.0);
            let frame = Transform::from_rotation(yaw * roll);
            let camera = view.transform(frame, frame).unwrap();
            assert!(camera.translation.distance(level.translation) < 1e-4);
            assert!(camera.rotation.abs_diff_eq(level.rotation, 1e-5));
        }
    }
}

#[test]
fn pose_updates_do_not_invalidate_mesh_bindings() {
    let mut world = World::new();
    let actor = world.spawn(SimulationEntity { id: 1, mesh: 2 });
    assert!(actor.contains::<Transform>());
    actor.despawn();

    let mut frame = [pose(1, 0.)];
    apply_frame(&mut world, &frame).unwrap();
    for (position, mesh, moved, rebound) in [
        (0., 2, false, false),
        (1., 2, true, false),
        (1., 3, false, true),
    ] {
        world.clear_trackers();
        frame[0].position[0] = position;
        frame[0].mesh = mesh;
        apply_frame(&mut world, &frame).unwrap();
        let (pose, binding) = world
            .query::<(Ref<Transform>, Ref<SimulationEntity>)>()
            .single(&world)
            .unwrap();
        assert_eq!(pose.is_changed(), moved);
        assert_eq!(binding.is_changed(), rebound);
    }
}

#[test]
fn plugin_coexists_with_host_entities_and_selects_latest_valid_snapshot() {
    use rumoca_adapter_bevy::{SimulationFrames, SimulationPlugin};
    let mut app = App::new();
    app.add_plugins(SimulationPlugin);
    let local = app.world_mut().spawn(Transform::default()).id();
    {
        let mut frames = app.world_mut().resource_mut::<SimulationFrames>();
        assert!(frames.submit(0, &[pose(1, 0.)]).unwrap());
        assert!(frames.submit(2, &[pose(2, 1.)]).unwrap());
        assert!(!frames.submit(1, &[]).unwrap());
        assert!(frames.submit(3, &[pose(2, f64::NAN)]).is_err());
    }
    app.update();
    let world = app.world_mut();
    assert_eq!(
        world.resource::<SimulationFrames>().presented_tick(),
        Some(2)
    );
    assert_eq!(
        world.query::<&SimulationEntity>().single(world).unwrap().id,
        2
    );
    assert!(
        !world
            .resource_mut::<SimulationFrames>()
            .submit(2, &[])
            .unwrap()
    );
    assert!(
        world
            .resource_mut::<SimulationFrames>()
            .submit(3, &[])
            .unwrap()
    );
    app.update();
    let world = app.world_mut();
    assert!(world.get::<Transform>(local).is_some());
    assert_eq!(world.query::<&SimulationEntity>().iter(world).count(), 0);
}
