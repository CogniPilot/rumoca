//! Hold the local clock through the initial scene upload. Later detail
//! requests, camera changes and weather effects never stop a running flight.
use bevy::{
    ecs::system::SystemParam,
    prelude::*,
    render::{ExtractSchedule, MainWorld, RenderApp, render_resource::PipelineCache},
    world_serialization::WorldInstanceReady,
};

#[derive(Component, Default)]
pub(super) struct InitialVisual {
    spawned: bool,
}

#[derive(Resource, Default)]
struct Pipelines {
    idle: bool,
}

fn observe_scene(event: On<WorldInstanceReady>, mut roots: Query<&mut InitialVisual>) {
    if let Ok(mut root) = roots.get_mut(event.entity) {
        root.spawned = true;
    }
}

fn sample_renderer(mut world: ResMut<MainWorld>, cache: Res<PipelineCache>) {
    world.resource_mut::<Pipelines>().idle = cache.waiting_pipelines().next().is_none();
}

pub(super) fn register(app: &mut App) {
    app.init_resource::<Pipelines>().add_observer(observe_scene);
    app.sub_app_mut(RenderApp)
        .add_systems(ExtractSchedule, sample_renderer);
}

#[derive(SystemParam)]
pub(super) struct Scene<'w, 's> {
    pipelines: Res<'w, Pipelines>,
    server: Res<'w, AssetServer>,
    visuals: Query<'w, 's, (&'static WorldAssetRoot, &'static InitialVisual)>,
    patches: Query<'w, 's, &'static super::view::tiles::Patch>,
}

impl Scene<'_, '_> {
    fn loaded(&self) -> Result<bool, String> {
        let mut ready = true;
        for patch in &self.patches {
            ready &= patch.loaded()?;
        }
        for (root, visual) in &self.visuals {
            let Some((asset, direct, tree)) = self.server.get_load_states(root.0.id()) else {
                ready = false;
                continue;
            };
            if asset.is_failed() || direct.is_failed() || tree.is_failed() {
                return Err(format!(
                    "Cannot load {:?} | {asset:?}, {direct:?}, {tree:?}",
                    root.0.path()
                ));
            }
            ready &= visual.spawned && tree.is_loaded();
        }
        Ok(ready)
    }
}

#[derive(Default)]
pub(super) struct Launch {
    frames: u8,
}

impl Launch {
    // Allow extraction, material specialization and the asynchronous shader
    // queue to see the newly spawned instances before releasing the clock.
    const STABLE: u8 = 4;

    pub fn waiting(&mut self, scene: &Scene) -> Result<bool, String> {
        if self.frames == Self::STABLE {
            return Ok(false);
        }
        Ok(self.observe(scene.loaded()?, scene.pipelines.idle))
    }

    fn observe(&mut self, spawned: bool, idle: bool) -> bool {
        if self.frames < Self::STABLE {
            self.frames = if spawned && idle { self.frames + 1 } else { 0 };
        }
        self.frames < Self::STABLE
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn newly_visible_materials_delay_launch_but_later_tiles_never_pause_it() {
        let mut gate = Launch::default();
        for _ in 0..10 {
            assert!(gate.observe(false, true));
        }
        assert!(gate.observe(true, true));
        assert!(gate.observe(true, false));
        for _ in 1..Launch::STABLE {
            assert!(gate.observe(true, true));
        }
        assert!(!gate.observe(true, true));
        assert!(!gate.observe(false, false));
    }
}
