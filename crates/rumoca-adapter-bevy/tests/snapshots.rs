use bevy_ecs::prelude::*;
use rumoca_adapter_bevy::{
    EntityPose, EntityRegistry, Error, SimulationEntity, SimulationFrames, SimulationSession,
    apply_frame, present_latest,
};
use std::collections::BTreeMap;

fn pose(id: u32, x: f64) -> EntityPose {
    EntityPose {
        id,
        mesh: 2,
        position: [x, 8.0, 9.0],
        quaternion: [1.0, 0.0, 0.0, 0.0],
    }
}

fn mirror(world: &World, session: SimulationSession, id: u32) -> Entity {
    world
        .resource::<EntityRegistry>()
        .entity(session, id)
        .unwrap()
}

fn snapshot(world: &mut World) -> BTreeMap<u32, EntityPose> {
    world
        .query::<&EntityPose>()
        .iter(world)
        .map(|pose| (pose.id, pose.clone()))
        .collect()
}

#[test]
fn decode_active_rows_without_reserving_zero_or_rounding_ids() {
    let row = [1., 2., 3., 1., 0., 0., 0.];
    let lone = EntityPose::from_enu_row(0., 0., &row).unwrap();
    assert_eq!((lone.id, lone.mesh), (0, 0));
    let last = f64::from(u32::MAX);
    assert_eq!(
        EntityPose::from_enu_row(last, 1., &row).unwrap().id,
        u32::MAX
    );
    for invalid in [-1., 1.5, last + 1., f64::NAN, f64::INFINITY] {
        assert!(EntityPose::from_enu_row(invalid, 0., &row).is_err());
        assert!(EntityPose::from_enu_row(1., invalid, &row).is_err());
    }
    assert_eq!(
        EntityPose::from_enu_row(0., 0., &row[1..]),
        Err(Error::InvalidRow)
    );
}

#[test]
fn invalid_late_row_cannot_change_membership_or_part_of_a_frame() {
    let mut world = World::new();
    apply_frame(&mut world, &[pose(1, 2.), pose(2, 4.)]).unwrap();
    let original = snapshot(&mut world);
    for invalid in [[0.; 4], [f64::NAN; 4], [f64::MAX; 4], [1e-15; 4]] {
        let mut last = pose(4, 3.);
        last.quaternion = invalid;
        assert_eq!(
            apply_frame(&mut world, &[pose(1, 10.), pose(3, 6.), last]),
            Err(Error::InvalidPose(4))
        );
        assert_eq!(snapshot(&mut world), original);
    }
    assert_eq!(
        apply_frame(&mut world, &[pose(2, 1.), pose(2, 8.)]),
        Err(Error::DuplicateId(2))
    );
    assert_eq!(snapshot(&mut world), original);
}

#[test]
fn full_precision_updates_do_not_rebind_a_mesh_or_touch_local_entities() {
    let mut world = World::new();
    let local = world.spawn_empty().id();
    let x = 1e9;
    apply_frame(&mut world, &[pose(7, x)]).unwrap();
    let entity = mirror(&world, SimulationSession::default(), 7);
    for (x, mesh, moved, rebound) in [
        (x, 2, false, false),
        (x + 0.001, 2, true, false),
        (x + 0.001, 4, true, true),
    ] {
        world.clear_trackers();
        let next = EntityPose { mesh, ..pose(7, x) };
        apply_frame(&mut world, std::slice::from_ref(&next)).unwrap();
        let (value, binding) = world
            .query::<(Ref<EntityPose>, Ref<SimulationEntity>)>()
            .get(&world, entity)
            .unwrap();
        assert_eq!(*value, next);
        assert_eq!(value.is_changed(), moved);
        assert_eq!(binding.is_changed(), rebound);
        #[cfg(feature = "transform")]
        assert!(
            !world
                .query::<Ref<bevy_transform::components::Transform>>()
                .get(&world, entity)
                .unwrap()
                .is_changed()
        );
    }
    apply_frame(&mut world, &[]).unwrap();
    assert!(world.get_entity(local).is_ok());
    assert!(world.get_entity(entity).is_err());
}

#[test]
fn external_despawn_cannot_redirect_updates_to_a_reused_entity_slot() {
    let mut world = World::new();
    apply_frame(&mut world, &[pose(7, 2.)]).unwrap();
    let old = mirror(&world, SimulationSession::default(), 7);
    world.despawn(old);
    let local = world.spawn_empty().id();
    apply_frame(&mut world, &[pose(7, 4.)]).unwrap();
    let new = mirror(&world, SimulationSession::default(), 7);
    assert_ne!(old, new);
    assert_ne!(new, local);
    assert_eq!(world.get::<EntityPose>(new), Some(&pose(7, 4.)));
    assert!(world.get::<SimulationEntity>(local).is_none());
}

#[test]
fn observers_see_complete_mirrors_in_stable_source_and_entity_order() {
    #[derive(Resource, Default)]
    struct Observed(Vec<(u64, u32)>);

    let mut world = World::new();
    world.init_resource::<Observed>();
    world.add_observer(
        |event: On<Add<SimulationEntity>>,
         query: Query<(&SimulationSession, &EntityPose)>,
         mut observed: ResMut<Observed>| {
            let (session, pose) = query.get(event.entity).unwrap();
            observed.0.push((session.source, pose.id));
        },
    );
    let mut frames = SimulationFrames::default();
    for source in [8, 1] {
        let session = SimulationSession { source, epoch: 3 };
        frames
            .submit_for(session, 1, &[pose(4, 1.), pose(2, 8.)])
            .unwrap();
    }
    world.insert_resource(frames);
    present_latest(&mut world);
    assert_eq!(
        world.resource::<Observed>().0,
        [(1, 2), (1, 4), (8, 2), (8, 4)]
    );
}

#[test]
fn sessions_reuse_ids_and_coalesce_per_source_at_the_host_barrier() {
    let mut world = World::new();
    let first = SimulationSession {
        source: 1,
        epoch: 5,
    };
    let other = SimulationSession {
        source: 2,
        epoch: 1,
    };
    let mut frames = SimulationFrames::default();
    assert!(frames.submit_for(other, 70, &[pose(1, 20.)]).unwrap());
    assert!(frames.submit_for(first, 2, &[pose(1, 5.)]).unwrap());
    assert!(frames.submit_for(first, 4, &[pose(1, 7.)]).unwrap());
    assert!(!frames.submit_for(first, 3, &[]).unwrap());
    assert_eq!(
        frames.submit_for(first, 5, &[pose(1, f64::NAN)]),
        Err(Error::InvalidPose(1))
    );
    assert_eq!(frames.presented_tick_for(first), None);
    world.insert_resource(frames);
    present_latest(&mut world);
    let a = mirror(&world, first, 1);
    let b = mirror(&world, other, 1);
    assert_ne!(a, b);
    assert_eq!(world.get::<EntityPose>(a), Some(&pose(1, 7.)));
    assert_eq!(world.get::<EntityPose>(b), Some(&pose(1, 20.)));
    let mut frames = world.resource_mut::<SimulationFrames>();
    assert_eq!(frames.presented_tick_for(first), Some(4));
    assert_eq!(frames.presented_tick_for(other), Some(70));
    assert!(!frames.submit_for(first, 4, &[]).unwrap());
    assert!(frames.submit_for(first, 5, &[]).unwrap());
    present_latest(&mut world);
    assert!(world.get_entity(a).is_err());
    assert_eq!(mirror(&world, other, 1), b);
}

#[test]
fn retiring_during_initialization_prevents_a_late_first_frame() {
    let session = SimulationSession {
        source: 4,
        epoch: 12,
    };
    let mut frames = SimulationFrames::default();
    assert!(frames.reset(session));
    assert!(frames.retire(session));
    assert!(!frames.submit_for(session, 0, &[pose(1, 2.)]).unwrap());
    assert!(!frames.reset(session));
    assert!(frames.reset(SimulationSession {
        epoch: 13,
        ..session
    }));
}

#[test]
fn reset_and_disconnect_discard_pending_and_late_worker_results() {
    let old = SimulationSession {
        source: 8,
        epoch: 5,
    };
    let new = SimulationSession {
        source: 8,
        epoch: 6,
    };
    let mut world = World::new();
    world.init_resource::<SimulationFrames>();
    let mut frames = world.resource_mut::<SimulationFrames>();
    assert!(frames.reset(old));
    assert!(frames.submit_for(old, 112, &[pose(7, 22.)]).unwrap());
    present_latest(&mut world);
    let previous = mirror(&world, old, 7);
    let mut frames = world.resource_mut::<SimulationFrames>();
    assert!(frames.submit_for(old, 113, &[pose(2, 44.)]).unwrap());
    assert!(!frames.submit_for(new, 0, &[]).unwrap());
    assert!(frames.reset(new));
    assert!(!frames.reset(new));
    assert!(!frames.reset(old));
    assert!(!frames.retire(old));
    assert!(!frames.submit_for(old, u64::MAX, &[pose(2, 45.)]).unwrap());
    assert!(frames.submit_for(new, 0, &[pose(7, 0.)]).unwrap());
    present_latest(&mut world);
    assert!(world.get_entity(previous).is_err());
    assert_ne!(mirror(&world, new, 7), previous);
    assert_eq!(snapshot(&mut world), BTreeMap::from([(7, pose(7, 0.))]));
    let mut frames = world.resource_mut::<SimulationFrames>();
    assert_eq!(frames.presented_tick_for(old), None);
    assert_eq!(frames.presented_tick_for(new), Some(0));
    assert!(frames.submit_for(new, 1, &[pose(2, 8.)]).unwrap());
    assert!(frames.retire(new));
    assert!(!frames.submit_for(new, 2, &[pose(2, 9.)]).unwrap());
    present_latest(&mut world);
    assert!(snapshot(&mut world).is_empty());
}

#[test]
fn accepted_worker_snapshots_match_synchronous_replay() {
    // A host such as LunCo publishes these fields only after accepting
    // the worker's ModelicaStepSample at its own simulation barrier.
    struct AcceptedStep {
        session_id: u64,
        step_id: u64,
        rows: [EntityPose; 2],
    }

    let (publisher, accepted) = std::sync::mpsc::channel();
    let worker = std::thread::spawn(move || -> Result<(), Error> {
        for step_id in 1..=25 {
            let x = step_id as f64 / 100.;
            publisher
                .send(AcceptedStep {
                    session_id: 12,
                    step_id,
                    rows: [
                        EntityPose::from_enu_row(3., 4., &[x, 0., 0., 1., 0., 0., 0.])?,
                        pose(1, -x),
                    ],
                })
                .unwrap();
        }
        Ok(())
    });

    let mut direct = World::new();
    let mut queued = World::new();
    queued.init_resource::<SimulationFrames>();
    for step in accepted {
        let session = SimulationSession {
            source: 0,
            epoch: step.session_id,
        };
        apply_frame(&mut direct, &step.rows).unwrap();
        assert!(
            queued
                .resource_mut::<SimulationFrames>()
                .submit_for(session, step.step_id, &step.rows)
                .unwrap()
        );
        present_latest(&mut queued);
        assert_eq!(snapshot(&mut direct), snapshot(&mut queued));
        assert_eq!(
            queued
                .resource::<SimulationFrames>()
                .presented_tick_for(session),
            Some(step.step_id)
        );
        assert_eq!(apply_frame(&mut queued, &[]), Err(Error::SequencedSource));
    }
    worker.join().unwrap().unwrap();
    assert_eq!(snapshot(&mut queued)[&3].position[0], 0.25);
}

#[cfg(feature = "app")]
#[test]
fn pre_update_presents_the_latest_valid_snapshot_before_host_reads() {
    use bevy_app::{App, PreUpdate};
    use rumoca_adapter_bevy::{SimulationPlugin, SimulationSet};
    let mut app = App::new();
    app.add_plugins(SimulationPlugin);
    app.add_systems(
        PreUpdate,
        (
            (|mut queue: ResMut<SimulationFrames>| {
                queue.submit(0, &[pose(1, 0.)]).unwrap();
                queue.submit(2, &[pose(2, 1.)]).unwrap();
                assert!(queue.submit(3, &[pose(2, f64::NAN)]).is_err());
            })
            .before(SimulationSet),
            (|q: Query<&EntityPose>, frames: Res<SimulationFrames>| {
                assert_eq!(q.single().unwrap(), &pose(2, 1.));
                assert_eq!(frames.presented_tick(), Some(2));
            })
            .after(SimulationSet),
        ),
    );
    app.update();
}
