//! Only the incoming root remains a resident in the planner. Its predecessor
//! stays visible until their complementary masks finish the handoff.

use bevy::prelude::*;
use rumoca_lab_bevy::renderer::{RenderMode, SceneryFade};

camera!(tile_transition, f32, [elapsed], [mix, done]);

#[derive(Component, Default)]
pub(in crate::launch) struct Transition {
    pub(super) prior: Option<Entity>,
    start: Option<f64>,
    meshes: Vec<(Entity, bool)>,
}

impl Transition {
    pub(super) fn new(prior: Option<Entity>) -> Self {
        Self { prior, ..default() }
    }
}

pub(in crate::launch) fn fade(
    mut commands: Commands,
    mut transitions: Query<(Entity, &mut Transition)>,
    time: Res<Time<Real>>,
    mode: Option<Res<RenderMode>>,
    children: Query<&Children>,
    meshes: Query<(), With<Mesh3d>>,
    mut masks: Query<&mut SceneryFade>,
) {
    let now = time.elapsed_secs_f64();
    for (id, mut state) in &mut transitions {
        let start = *state.start.get_or_insert(now);
        let frame = tile_transition::project((now - start) as f32);
        if frame.done > 0. || mode.as_deref() == Some(&RenderMode::Ray) {
            if let Some(old) = state.prior {
                commands.entity(old).try_despawn();
            }
            for &(part, outgoing) in &state.meshes {
                if !outgoing {
                    commands.entity(part).try_remove::<SceneryFade>();
                }
            }
            commands.entity(id).remove::<Transition>();
            continue;
        }
        if state.is_added() {
            for root in [Some(id), state.prior].into_iter().flatten() {
                state.meshes.extend(
                    children
                        .iter_descendants(root)
                        .filter(|&mesh| meshes.contains(mesh))
                        .map(|mesh| (mesh, root != id)),
                );
            }
        }
        for &(part, outgoing) in &state.meshes {
            let next = SceneryFade::new(frame.mix, outgoing);
            if let Ok(mut mask) = masks.get_mut(part) {
                mask.set_if_neq(next);
            } else {
                commands.entity(part).try_insert(next);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    #[test]
    fn first_load_and_swap_fade_then_release_every_outgoing_mesh() {
        for replace in [false, true] {
            let mut app = App::new();
            app.init_resource::<Time<Real>>().add_systems(Update, fade);
            let old = replace.then(|| app.world_mut().spawn_empty().id());
            let old_mesh =
                old.map(|id| app.world_mut().spawn((ChildOf(id), Mesh3d::default())).id());
            let new = app.world_mut().spawn(Transition::new(old)).id();
            let part = app
                .world_mut()
                .spawn((ChildOf(new), Mesh3d::default()))
                .id();
            app.update();
            assert_eq!(
                app.world().get::<SceneryFade>(part),
                Some(&SceneryFade::new(0., false))
            );
            if let Some(outgoing) = old_mesh {
                assert_eq!(
                    app.world().get::<SceneryFade>(outgoing),
                    Some(&SceneryFade::new(0., true))
                );
            }
            app.world_mut()
                .resource_mut::<Time<Real>>()
                .advance_by(Duration::from_secs(3));
            app.update();
            assert!(app.world().get::<Transition>(new).is_none());
            assert!(app.world().get::<SceneryFade>(part).is_none());
            for id in old.into_iter().chain(old_mesh) {
                assert!(app.world().get_entity(id).is_err());
            }
        }
    }
}
