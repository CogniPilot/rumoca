use crate::{EntityPose, Error, Result, SimulationEntity};
#[cfg(feature = "app")]
use bevy_app::{App, Plugin, PreUpdate};
use bevy_ecs::prelude::*;
#[cfg(feature = "transform")]
use bevy_transform::components::Transform;
use std::collections::BTreeMap;

/// A host-assigned participant and one incarnation of its solver. Different
/// participants may publish identical Modelica IDs and run at different rates.
#[derive(Component, Debug, Default, Clone, Copy, PartialEq, Eq)]
#[component(immutable)]
pub struct SimulationSession {
    pub source: u64,
    pub epoch: u64,
}

#[derive(Resource, Default)]
pub struct EntityRegistry(BTreeMap<u64, Members>);

struct Members {
    epoch: u64,
    entities: BTreeMap<u32, Entity>,
}

impl EntityRegistry {
    /// Resolve an ID from the last presented snapshot of this session.
    pub fn entity(&self, session: SimulationSession, id: u32) -> Option<Entity> {
        let members = self.0.get(&session.source)?;
        if members.epoch != session.epoch {
            return None;
        }
        members.entities.get(&id).copied()
    }
}

#[cfg(feature = "app")]
pub struct SimulationPlugin;

#[cfg(feature = "app")]
#[derive(SystemSet, Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SimulationSet;

#[cfg(feature = "app")]
impl Plugin for SimulationPlugin {
    fn build(&self, app: &mut App) {
        app.init_resource::<SimulationFrames>()
            .add_systems(PreUpdate, present_latest.in_set(SimulationSet));
    }
}

struct CheckedPose {
    pose: EntityPose,
    #[cfg(feature = "transform")]
    transform: Transform,
}

#[derive(Default)]
struct CheckedFrame(BTreeMap<u32, CheckedPose>);

impl CheckedFrame {
    fn new(poses: &[EntityPose]) -> Result<Self> {
        let mut checked = BTreeMap::new();
        for pose in poses {
            #[cfg(not(feature = "transform"))]
            pose.check()?;
            let item = CheckedPose {
                pose: pose.clone(),
                #[cfg(feature = "transform")]
                transform: pose.transform()?,
            };
            if checked.insert(pose.id, item).is_some() {
                return Err(Error::DuplicateId(pose.id));
            }
        }
        Ok(Self(checked))
    }
}

#[derive(Default)]
struct Stream {
    epoch: u64,
    pending: Option<(u64, CheckedFrame)>,
    presented: Option<u64>,
    clear: bool,
    retired: bool,
}

/// Presentation inbox for complete snapshots of accepted worker results.
/// Multiple submissions between draws coalesce independently per source.
/// Never use this lossy inbox to advance physics or transport commands.
#[derive(Resource, Default)]
pub struct SimulationFrames {
    streams: BTreeMap<u64, Stream>,
}

impl SimulationFrames {
    pub fn presented_tick(&self) -> Option<u64> {
        self.presented_tick_for(SimulationSession::default())
    }

    pub fn presented_tick_for(&self, session: SimulationSession) -> Option<u64> {
        let stream = self.streams.get(&session.source)?;
        if stream.epoch != session.epoch || stream.retired {
            return None;
        }
        stream.presented
    }

    /// Begin a new epoch before accepting its worker results. Repeating or
    /// rolling back the epoch cannot discard a live session. The next
    /// presentation removes the previous incarnation, including reused IDs.
    pub fn reset(&mut self, session: SimulationSession) -> bool {
        if self
            .streams
            .get(&session.source)
            .is_some_and(|s| s.epoch >= session.epoch)
        {
            return false;
        }
        self.streams.insert(
            session.source,
            Stream {
                epoch: session.epoch,
                clear: true,
                ..Default::default()
            },
        );
        true
    }

    /// Forget pending work and remove this session's mirrors on the next draw.
    /// Retain its epoch to reject in-flight completions after disconnection.
    pub fn retire(&mut self, session: SimulationSession) -> bool {
        let Some(stream) = self.streams.get_mut(&session.source) else {
            return false;
        };
        if stream.epoch != session.epoch || stream.retired {
            return false;
        }
        stream.retired = true;
        stream.clear = true;
        stream.pending = None;
        true
    }

    /// Submit to the single default session (source 0, epoch 0).
    pub fn submit(&mut self, tick: u64, poses: &[EntityPose]) -> Result<bool> {
        self.submit_for(SimulationSession::default(), tick, poses)
    }

    /// The first valid frame establishes a source's initial epoch. Only the
    /// host can change it via [`Self::reset`]. Stale or duplicate results return
    /// false. Invalid frames leave the queue and the displayed world intact.
    pub fn submit_for(
        &mut self,
        session: SimulationSession,
        tick: u64,
        poses: &[EntityPose],
    ) -> Result<bool> {
        if let Some(stream) = self.streams.get(&session.source) {
            let latest = stream.pending.as_ref().map(|p| p.0).or(stream.presented);
            if stream.retired || stream.epoch != session.epoch || latest.is_some_and(|t| tick <= t)
            {
                return Ok(false);
            }
        }
        let checked = CheckedFrame::new(poses)?;
        let stream = self
            .streams
            .entry(session.source)
            .or_insert_with(|| Stream {
                epoch: session.epoch,
                ..Default::default()
            });
        stream.pending = Some((tick, checked));
        Ok(true)
    }
}

/// Present pending sessions in source order. Headless hosts may run this at
/// their own publication barrier. The app plugin schedules it in PreUpdate.
pub fn present_latest(world: &mut World) {
    let Some(frames) = world.get_resource::<SimulationFrames>() else {
        return;
    };
    let ready: Vec<_> = frames
        .streams
        .iter()
        .filter(|(_, stream)| stream.clear || stream.pending.is_some())
        .map(|(&source, _)| source)
        .collect();
    for source in ready {
        let mut frames = world.resource_mut::<SimulationFrames>();
        let stream = frames.streams.get_mut(&source).unwrap();
        let session = SimulationSession {
            source,
            epoch: stream.epoch,
        };
        stream.clear = false;
        // Reserve the tick before firing ECS hooks. A hook may submit the
        // next snapshot, but cannot requeue an earlier one during this commit.
        let frame = if let Some((tick, frame)) = stream.pending.take() {
            stream.presented = Some(tick);
            frame
        } else {
            CheckedFrame::default()
        };
        commit(world, session, frame);
    }
}

/// Apply one complete, synchronous snapshot. This owns the default source.
/// For sequenced worker results use [`SimulationFrames`] and [`present_latest`].
pub fn apply_frame(world: &mut World, poses: &[EntityPose]) -> Result<()> {
    if world
        .get_resource::<SimulationFrames>()
        .is_some_and(|frames| frames.streams.contains_key(&0))
    {
        return Err(Error::SequencedSource);
    }
    commit(
        world,
        SimulationSession::default(),
        CheckedFrame::new(poses)?,
    );
    Ok(())
}

fn commit(world: &mut World, session: SimulationSession, frame: CheckedFrame) {
    world.init_resource::<EntityRegistry>();
    let prior = world
        .resource_mut::<EntityRegistry>()
        .0
        .remove(&session.source);
    let mut entities = BTreeMap::new();
    if let Some(previous) = prior {
        let owner = SimulationSession {
            source: session.source,
            epoch: previous.epoch,
        };
        entities = previous.entities;
        entities.retain(|id, entity| {
            if world.get::<SimulationSession>(*entity) != Some(&owner) {
                return false;
            }
            if owner == session && frame.0.contains_key(id) {
                return true;
            }
            world.despawn(*entity);
            false
        });
    }
    for (id, item) in frame.0 {
        let identity = SimulationEntity {
            id,
            mesh: item.pose.mesh,
        };
        let Some(&entity) = entities.get(&id) else {
            let entity = world.spawn((
                session,
                identity,
                item.pose,
                #[cfg(feature = "transform")]
                item.transform,
            ));
            entities.insert(id, entity.id());
            continue;
        };
        let mut entity = world.entity_mut(entity);
        if entity.get::<SimulationEntity>() != Some(&identity) {
            entity.insert(identity);
        }
        if entity.get::<EntityPose>() != Some(&item.pose) {
            entity.insert(item.pose);
        }
        #[cfg(feature = "transform")]
        if entity.get::<Transform>() != Some(&item.transform) {
            entity.insert(item.transform);
        }
    }
    if !entities.is_empty() {
        world.resource_mut::<EntityRegistry>().0.insert(
            session.source,
            Members {
                epoch: session.epoch,
                entities,
            },
        );
    }
}
