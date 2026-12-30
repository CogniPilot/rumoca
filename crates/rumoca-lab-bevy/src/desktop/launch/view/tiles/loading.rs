//! Own in-flight work on the tile entity, so a view change cancels even a
//! partially spawned GLB without replacing the surface beneath the camera.
use super::{Item, Patch, Plan, Request, SceneryTile, Transition, tile_queue};
use crate::launch::view::Content;
use bevy::{
    ecs::system::SystemParam,
    gltf::GltfAssetLabel,
    prelude::*,
    tasks::{AsyncComputeTaskPool, Task, block_on, poll_once},
};

#[derive(Component)]
pub(in crate::launch) enum Pending {
    Preparing(Task<Result<String, String>>),
    Spawning,
    Retry(f64),
}

#[derive(SystemParam)]
pub(in crate::launch) struct Stream<'w, 's> {
    commands: Commands<'w, 's>,
    server: Res<'w, AssetServer>,
    frame: Local<'s, f64>,
    tiles: Query<'w, 's, (Entity, &'static SceneryTile, Has<Pending>)>,
    transitions: Query<'w, 's, &'static Transition>,
    requests: Query<
        'w,
        's,
        (
            &'static mut Pending,
            Option<&'static WorldAssetRoot>,
            Has<Children>,
        ),
    >,
}

enum Progress {
    Loading,
    Ready,
    Failed(String),
    Waiting,
    Retry,
}

fn progress(
    pending: &mut Pending,
    root: Option<&WorldAssetRoot>,
    spawned: bool,
    frame: f64,
    server: &AssetServer,
    entity: &mut EntityCommands,
) -> Progress {
    match pending {
        Pending::Preparing(task) => match block_on(poll_once(task)) {
            Some(Ok(file)) => {
                let scene = server.load(GltfAssetLabel::Scene(0).from_asset(file));
                entity.insert(WorldAssetRoot(scene));
                *pending = Pending::Spawning;
                Progress::Loading
            }
            Some(Err(error)) => Progress::Failed(error),
            None => Progress::Loading,
        },
        Pending::Spawning => {
            let Some((asset, direct, tree)) = root.and_then(|r| server.get_load_states(r.0.id()))
            else {
                return Progress::Loading;
            };
            if asset.is_failed() || direct.is_failed() || tree.is_failed() {
                return Progress::Failed(format!("{asset:?}, {direct:?}, {tree:?}"));
            }
            if spawned && asset.is_loaded() && tree.is_loaded() {
                return Progress::Ready;
            }
            Progress::Loading
        }
        Pending::Retry(deadline) if frame >= *deadline => Progress::Retry,
        Pending::Retry(_) => Progress::Waiting,
    }
}

fn promote(commands: &mut Commands, entity: Entity, prior: Option<Entity>) {
    commands
        .entity(entity)
        .remove::<Pending>()
        .insert((Visibility::Inherited, Transition::new(prior)));
    if let Some(old) = prior {
        commands.entity(old).remove::<SceneryTile>();
    }
}

impl Stream<'_, '_> {
    pub fn update(
        &mut self,
        world: &Item,
        patch: &mut Patch,
        route: [Vec3; 2],
        eye: &Transform,
        projection: &Projection,
    ) {
        *self.frame += 1.;
        let plan = super::plan(world, patch, route, eye, projection, self.tiles.iter());
        if !patch.needed.is_empty() && !plan.jobs.iter().any(|job| patch.requires(job)) {
            patch.needed.clear();
        }
        self.advance(world, patch, plan);
    }

    fn advance(&mut self, world: &Item, patch: &mut Patch, plan: Plan) {
        for id in plan.retired {
            if let Ok(transition) = self.transitions.get(id)
                && let Some(prior) = transition.prior
            {
                self.commands.entity(prior).try_despawn();
            }
            self.commands.entity(id).despawn();
        }
        let mut busy = 0.;
        let mut queued = Vec::new();
        for job in plan.jobs {
            let Some(id) = job.pending else {
                queued.push(job);
                continue;
            };
            let Ok((mut state, root, spawned)) = self.requests.get_mut(id) else {
                continue;
            };
            let status = progress(
                &mut state,
                root,
                spawned,
                *self.frame,
                &self.server,
                &mut self.commands.entity(id),
            );
            match status {
                Progress::Loading => busy += 1.,
                Progress::Waiting => (),
                Progress::Ready if job.prior.is_some_and(|old| self.transitions.contains(old)) => {
                    busy += 1.
                }
                Progress::Ready => promote(&mut self.commands, id, job.prior),
                Progress::Failed(error) => {
                    if patch.requires(&job) {
                        patch.error = Some(format!(
                            "Cannot load spawn tile {} ({:?}) in {}: {error}",
                            job.index, job.layer, world.name
                        ));
                        patch.needed.clear();
                    }
                    warn!(
                        "Could not open tile {} in {}: {error}",
                        job.index, world.name
                    );
                    self.commands.entity(id).despawn();
                    let deadline = tile_queue::project(*self.frame, busy, -1.).retryAt;
                    self.spawn(&job, Pending::Retry(deadline));
                }
                Progress::Retry => {
                    self.commands.entity(id).despawn();
                    queued.push(job);
                }
            }
        }
        let slots = tile_queue::project(*self.frame, busy, -1.).slots as usize;
        for job in queued.into_iter().take(slots) {
            let stage = world.tiles[job.index].stage(&world.id, job.index, job.layer);
            let task = AsyncComputeTaskPool::get()
                .spawn(async move { stage().map_err(|e| e.to_string()) });
            self.spawn(&job, Pending::Preparing(task));
        }
    }

    fn spawn(&mut self, job: &Request, pending: Pending) {
        self.commands.spawn((
            Content,
            SceneryTile {
                index: job.index,
                layer: job.layer,
            },
            pending,
            Visibility::Hidden,
        ));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::launch::catalog::TileLayer;

    fn sample() -> App {
        let mut app = App::new();
        let mut world = Item::default();
        world.tiles.push(
            serde_json::from_str(
                r#"{"minX":0,"maxX":10,"minZ":-10,"maxZ":0,"near":"a","far":"b","interior":"c"}"#,
            )
            .unwrap(),
        );
        app.add_plugins((MinimalPlugins, AssetPlugin::default()))
            .init_asset::<WorldAsset>()
            .add_systems(Update, move |mut stream: Stream| {
                stream.update(
                    &world,
                    &mut Patch::default(),
                    [Vec3::ZERO; 2],
                    &Transform::IDENTITY,
                    &Projection::Perspective(default()),
                );
            });
        app
    }

    fn surface(app: &mut App) -> Entity {
        app.world_mut()
            .spawn((
                SceneryTile {
                    index: 0,
                    layer: TileLayer::Far,
                },
                Visibility::Inherited,
            ))
            .id()
    }

    #[test]
    fn ready_assets_wait_for_instance_then_hand_off_the_old_shell_to_the_transition() {
        let mut app = sample();
        let old = surface(&mut app);
        let scene = app
            .world()
            .resource::<AssetServer>()
            .add(WorldAsset::new(World::new()));
        let new = app
            .world_mut()
            .spawn((
                SceneryTile {
                    index: 0,
                    layer: TileLayer::Near,
                },
                Pending::Spawning,
                WorldAssetRoot(scene),
                Visibility::Hidden,
            ))
            .id();
        app.update();
        assert!(app.world().get_entity(old).is_ok());
        assert_eq!(
            app.world().get::<Visibility>(new),
            Some(&Visibility::Hidden)
        );
        assert_eq!(
            app.world_mut()
                .query::<&SceneryTile>()
                .iter(app.world())
                .count(),
            2
        );
        app.world_mut().spawn(ChildOf(new));
        app.update();
        assert!(app.world().get_entity(old).is_ok());
        assert!(app.world().get::<SceneryTile>(old).is_none());
        assert_eq!(app.world().get::<Transition>(new).unwrap().prior, Some(old));
        assert!(app.world().get::<Pending>(new).is_none());
        assert_eq!(
            app.world().get::<Visibility>(new),
            Some(&Visibility::Inherited)
        );
    }

    #[test]
    fn failed_upgrade_keeps_the_resident_and_obeys_modelica_backoff() {
        let mut app = sample();
        let old = surface(&mut app);
        app.world_mut().spawn((
            SceneryTile {
                index: 0,
                layer: TileLayer::Near,
            },
            Pending::Preparing(
                AsyncComputeTaskPool::get().spawn(async { Err("missing tile".into()) }),
            ),
            Visibility::Hidden,
        ));
        let mut waiting = app.world_mut().query::<&Pending>();
        for frame in 1..=100 {
            app.update();
            if let Pending::Retry(deadline) = waiting.single(app.world()).unwrap() {
                assert_eq!(*deadline, frame as f64 + 20.);
                break;
            }
            std::thread::sleep(std::time::Duration::from_millis(1));
        }
        assert!(matches!(
            waiting.single(app.world()).unwrap(),
            Pending::Retry(_)
        ));
        for _ in 0..19 {
            app.update();
        }
        assert!(matches!(
            waiting.single(app.world()).unwrap(),
            Pending::Retry(_)
        ));
        app.update();
        assert!(matches!(
            waiting.single(app.world()).unwrap(),
            Pending::Preparing(_)
        ));
        assert!(app.world().get_entity(old).is_ok());
    }
}
