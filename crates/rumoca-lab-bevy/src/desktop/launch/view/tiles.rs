//! Project the current camera and residency into the Modelica scenery rules.
use super::SceneryTile;
use crate::launch::catalog::{Item, Tile, TileLayer};
use bevy::{camera::primitives::Aabb, prelude::*};
use std::collections::BTreeMap;

camera!(
    tile_profile,
    f32,
    [detail, extent, altitude, ceiling],
    [nearRange, farRange, high]
);
camera!(
    tile_footprint,
    f32,
    [minX, maxX, minZ, maxZ, x, z],
    [distance]
);
camera!(
    tile_launch,
    f32,
    [
        distance,
        initialGround,
        hasLayers,
        generated,
        hasRooms,
        up,
        base,
        top
    ],
    [surface, rooms]
);
camera!(
    tile_travel,
    f64,
    [x, z, seconds, priorX, priorZ, priorSeconds, leadX, leadZ],
    [aheadX, aheadZ]
);

/// The track belongs to the observed entity. A newly placed subject starts
/// without a velocity estimate, even at the same simulation timestamp.
#[derive(Component, Default)]
pub(in crate::launch) struct Track {
    prior: Option<(Vec3, f64)>,
    lead: [f64; 2],
}

impl Track {
    pub(super) fn observe(&mut self, position: Vec3, seconds: f64) -> [Vec3; 2] {
        let (prior, time) = self
            .prior
            .replace((position, seconds))
            .unwrap_or((position, seconds));
        let [x, y, z] = position.as_dvec3().to_array();
        let point = tile_travel::project(
            x,
            z,
            seconds,
            prior.x.into(),
            prior.z.into(),
            time,
            self.lead[0],
            self.lead[1],
        );
        self.lead = [point.aheadX - x, point.aheadZ - z];
        [
            position,
            Vec3::new(point.aheadX as f32, y as f32, point.aheadZ as f32),
        ]
    }
}

camera!(
    tile_envelope,
    f32,
    [minX, maxX, minZ, maxZ, minY, maxY],
    [lowX, lowY, lowZ, highX, highY, highZ]
);
camera!(
    tile_choice,
    f32,
    [
        focus, eye, route, nearRange, farRange, active, wasNear, resident, high
    ],
    [visible, detailed, priority]
);
camera!(
    tile_interior,
    f32,
    [eye, detailed, nearReady, active],
    [visible, priority]
);

fn distance(tile: &Tile, point: Vec3) -> f32 {
    tile_footprint::project(
        tile.min_x, tile.max_x, tile.min_z, tile.max_z, point.x, point.z,
    )
    .distance
}

fn bounds(tile: &Tile) -> Aabb {
    let b = tile_envelope::project(
        tile.min_x, tile.max_x, tile.min_z, tile.max_z, tile.min_y, tile.max_y,
    );
    Aabb::from_min_max(
        Vec3::new(b.lowX, b.lowY, b.lowZ),
        Vec3::new(b.highX, b.highY, b.highZ),
    )
}

camera!(
    tile_queue,
    f64,
    [frame, busy, concurrency],
    [slots, retryAt]
);

#[derive(Debug, PartialEq)]
struct Request {
    index: usize,
    layer: TileLayer,
    priority: f32,
    prior: Option<Entity>,
    pending: Option<Entity>,
}

#[derive(Default)]
pub(in crate::launch) struct Plan {
    pub retired: Vec<Entity>,
    jobs: Vec<Request>,
}

impl Plan {
    pub fn settled(&self) -> bool {
        self.retired.is_empty() && self.jobs.is_empty()
    }

    fn schedule(
        &mut self,
        index: usize,
        layer: TileLayer,
        priority: f32,
        slot: Slot,
        in_view: bool,
    ) {
        let wanted = in_view && slot.resident.is_none_or(|(_, current)| current != layer);
        let pending = match slot.pending {
            Some((entity, current)) if wanted && current == layer => Some(entity),
            Some((entity, _)) => {
                self.retired.push(entity);
                None
            }
            None => None,
        };
        if wanted {
            self.jobs.push(Request {
                index,
                layer,
                priority,
                prior: slot.resident.map(|(id, _)| id),
                pending,
            });
        }
    }

    #[cfg(test)]
    fn next(&self) -> Option<(usize, TileLayer, Option<Entity>)> {
        self.jobs.first().map(|r| (r.index, r.layer, r.prior))
    }
}

#[derive(Default)]
struct Slot {
    resident: Option<(Entity, TileLayer)>,
    pending: Option<(Entity, TileLayer)>,
}

/// Owned by the new subject. A later camera move cannot re-arm the launch gate.
#[derive(Component, Default)]
pub(in crate::launch) struct Patch {
    needed: Vec<(usize, TileLayer)>,
    error: Option<String>,
}

impl Patch {
    pub(super) fn new(world: &Item, [east, north, up]: [f32; 3]) -> Self {
        let mut patch = Self::default();
        for (index, tile) in world.tiles.iter().enumerate() {
            let layer = tile_launch::project(
                distance(tile, Vec3::new(east, up, -north)),
                f32::from(world.streaming.initial_ground),
                f32::from(!world.files.is_empty()),
                f32::from(tile.recipe.is_some() && !tile.ground),
                f32::from(tile.interior.is_some()),
                up,
                tile.min_y,
                tile.max_y,
            );
            if layer.surface > 0. {
                patch.needed.push((index, TileLayer::Near));
            }
            if layer.rooms > 0. {
                patch.needed.push((index, TileLayer::Interior));
            }
        }
        patch
    }

    pub(in crate::launch) fn loaded(&self) -> Result<bool, String> {
        match &self.error {
            Some(error) => Err(error.clone()),
            None => Ok(self.needed.is_empty()),
        }
    }

    fn requires(&self, job: &Request) -> bool {
        self.needed.contains(&(job.index, job.layer))
    }
}

impl Slot {
    fn level(&self) -> Option<TileLayer> {
        self.pending.or(self.resident).map(|(_, layer)| layer)
    }
}

pub(in crate::launch) fn plan<'a>(
    world: &Item,
    patch: &Patch,
    [center, ahead]: [Vec3; 2],
    camera: &Transform,
    projection: &Projection,
    active: impl Iterator<Item = (Entity, &'a SceneryTile, bool)>,
) -> Plan {
    let config = &world.streaming;
    let frustum = config
        .frustum
        .then(|| projection.compute_frustum(&GlobalTransform::from(*camera)));
    let profile = tile_profile::project(
        config.near.unwrap_or(-1.),
        config.far.unwrap_or(-1.),
        camera.translation.y,
        config.height.filter(|_| config.frustum).unwrap_or(f32::MAX),
    );
    let mut slots = BTreeMap::new();
    for (entity, tile, pending) in active {
        let slot = slots
            .entry((tile.index, tile.layer == TileLayer::Interior))
            .or_insert_with(Slot::default);
        let entry = Some((entity, tile.layer));
        if pending {
            slot.pending = entry;
        } else {
            slot.resident = entry;
        }
    }
    let mut plan = Plan::default();
    for (index, tile) in world.tiles.iter().enumerate() {
        let key = (index, false);
        let slot = slots.get(&key);
        let focus = distance(tile, center);
        let eye = distance(tile, camera.translation);
        let choice = tile_choice::project(
            focus,
            eye,
            distance(tile, ahead),
            profile.nearRange,
            profile.farRange,
            f32::from(slot.is_some()),
            f32::from(slot.and_then(Slot::level) == Some(TileLayer::Near)),
            f32::from(slot.and_then(|s| s.resident).is_some()),
            profile.high,
        );
        let initial = patch.needed.contains(&(index, TileLayer::Near));
        if !initial && choice.visible == 0. {
            continue;
        }
        let surface = slots.remove(&key).unwrap_or_default();
        let near_ready = matches!(surface.resident, Some((_, TileLayer::Near)));
        let shell = if initial || choice.detailed > 0. || tile.same_shell() {
            TileLayer::Near
        } else {
            TileLayer::Far
        };
        let in_view = frustum
            .as_ref()
            .is_none_or(|f| f.intersects_obb_identity(&bounds(tile)));
        plan.schedule(index, shell, choice.priority, surface, initial || in_view);
        if tile.interior.is_some() {
            let key = (index, true);
            let rooms = tile_interior::project(
                eye,
                choice.detailed,
                f32::from(near_ready),
                f32::from(slots.contains_key(&key)),
            );
            let indoor = patch.needed.contains(&(index, TileLayer::Interior));
            if indoor || rooms.visible > 0. {
                let slot = slots.remove(&key).unwrap_or_default();
                plan.schedule(
                    index,
                    TileLayer::Interior,
                    rooms.priority,
                    slot,
                    indoor || in_view,
                );
            }
        }
    }
    for slot in slots.into_values() {
        plan.retired.extend(
            slot.resident
                .into_iter()
                .chain(slot.pending)
                .map(|(id, _)| id),
        );
    }
    plan.jobs.sort_by(|a, b| {
        patch
            .requires(b)
            .cmp(&patch.requires(a))
            .then_with(|| a.priority.total_cmp(&b.priority))
    });
    plan
}

mod loading;
pub(in crate::launch) use loading::{Pending, Stream};
mod transition;
pub(in crate::launch) use transition::{Transition, fade};

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn launch_covers_both_sides_of_a_seam_the_road_and_the_room() {
        let mut world = Item::default();
        world.files.push("global.glb".into());
        for (left, right, room, recipe) in [
            (-100, 0, Some("room"), None),
            (0, 100, None, None),
            (-20, 20, None, None),
            (-100, 0, None, Some("district.json.gz")),
            (-100, -50, None, None),
        ] {
            world.tiles.push(
                serde_json::from_value(serde_json::json!({
                    "minX":left,"maxX":right,"minZ":-100,"maxZ":-10,"minY":140,"maxY":150,
                    "near":"near","far":"far","interior":room,"recipe":recipe
                }))
                .unwrap(),
            );
        }
        let spawn = [0.001, 50., 151.];
        assert!(Patch::new(&world, spawn).loaded().unwrap());
        world.streaming = serde_json::from_str(r#"{"initialGround":true,"frustum":true}"#).unwrap();
        let patch = Patch::new(&world, spawn);
        assert!(!patch.loaded().unwrap());
        use TileLayer::{Interior, Near};
        assert_eq!(
            patch.needed,
            [(0, Near), (0, Interior), (1, Near), (2, Near)]
        );
        assert_eq!(
            Patch::new(&world, [0.001, 50., 350.]).needed,
            [(0, Near), (1, Near), (2, Near)]
        );
        assert!(Patch::new(&world, [-3100., 50., 151.]).loaded().unwrap());
        // Looking away from the launch site cannot starve the initial requests.
        let plan = plan(
            &world,
            &patch,
            [Vec3::new(0., 151., -50.); 2],
            &Transform::from_xyz(0., 151., -500.),
            &Projection::Perspective(default()),
            std::iter::empty(),
        );
        let jobs: Vec<_> = plan.jobs.iter().map(|j| (j.index, j.layer)).collect();
        assert_eq!(jobs, [(0, Near), (1, Near), (2, Near), (0, Interior)]);
    }

    #[test]
    fn travel_follows_ground_track_across_redraws_and_discards_discontinuities() {
        let mut track = Track::default();
        let mut ahead = |x, z, t| track.observe(Vec3::new(x, 200., z), t)[1].xz();
        assert_eq!(ahead(0., 0., 3.), Vec2::ZERO);
        assert_eq!(ahead(3., -4., 3.25), Vec2::new(51., -68.));
        assert_eq!(ahead(3., -4., 3.25), Vec2::new(51., -68.));
        assert_eq!(ahead(3., 36., 3.5), Vec2::new(3., 236.));
        assert_eq!(ahead(3., 36., 3.75), Vec2::new(3., 36.));
        assert_eq!(ahead(0., 0., 0.), Vec2::ZERO);
        assert_eq!(ahead(900., 0., 0.25), Vec2::new(900., 0.));
        assert_eq!(ahead(901., 0., 5.), Vec2::new(901., 0.));
    }

    #[test]
    fn prefetch_upgrades_only_the_approaching_shell() {
        let mut world = Item::default();
        for x in [220., -230.] {
            world.tiles.push(
                serde_json::from_value(serde_json::json!({
                    "minX":x,"maxX":x+10.,"minZ":-5,"maxZ":5,
                    "near":"detail","far":"coarse","interior":"rooms"
                }))
                .unwrap(),
            );
        }
        let mut track = Track::default();
        track.observe(Vec3::NEG_X * 5., 0.);
        let plan = plan(
            &world,
            &default(),
            track.observe(Vec3::ZERO, 0.25),
            &Transform::IDENTITY,
            &Projection::Perspective(default()),
            std::iter::empty(),
        );
        let layers: Vec<_> = plan.jobs.iter().map(|job| (job.index, job.layer)).collect();
        assert_eq!(layers, [(0, TileLayer::Near), (1, TileLayer::Far)]);
    }

    #[test]
    fn alpine_envelopes_include_survey_heights_with_or_without_a_measured_range() {
        let mut world = Item::default();
        world.streaming.frustum = true;
        let camera = Transform::from_xyz(0., 2890., 0.);
        let projection = Projection::Perspective(default());
        for (low, high, visible) in [(0, 0, true), (2800, 3290, true), (160, 210, false)] {
            let tile = serde_json::json!({
                "minX": 0, "maxX": 50, "minZ": -80, "maxZ": -70,
                "minY": low, "maxY": high, "near": "a", "far": "b"
            });
            world.tiles = vec![serde_json::from_value(tile).unwrap()];
            let p = plan(
                &world,
                &default(),
                [camera.translation; 2],
                &camera,
                &projection,
                std::iter::empty(),
            );
            assert_eq!(p.next().is_some(), visible);
        }
    }

    #[test]
    fn queued_district_detail_obeys_the_catalog_and_retains_the_old_surface() {
        let mut world = Item::default();
        world.streaming =
            serde_json::from_str(r#"{"near":520,"far":4500,"height":120,"frustum":true}"#).unwrap();
        let tile: Tile = serde_json::from_str(
            r#"{"minX":0,"maxX":50,"minZ":-500,"maxZ":-499,"near":"a","far":"b"}"#,
        )
        .unwrap();
        world.tiles.push(tile);
        let projection = Projection::Perspective(default());
        let test = |camera: Transform, active: &[(Entity, SceneryTile)]| {
            plan(
                &world,
                &default(),
                [Vec3::ZERO; 2],
                &camera,
                &projection,
                active.iter().map(|(id, tile)| (*id, tile, false)),
            )
        };
        assert_eq!(
            test(Transform::IDENTITY, &[]).next(),
            Some((0, TileLayer::Near, None))
        );
        let current = [(
            Entity::PLACEHOLDER,
            SceneryTile {
                index: 0,
                layer: TileLayer::Near,
            },
        )];
        let turn = Transform::from_rotation(Quat::from_rotation_y(std::f32::consts::PI));
        assert!(test(turn, &[]).next().is_none());
        assert!(test(turn, &current).retired.is_empty());
        let high = test(Transform::from_xyz(0., 121., 0.), &current);
        assert!(high.retired.is_empty());
        assert_eq!(
            high.next(),
            Some((0, TileLayer::Far, Some(Entity::PLACEHOLDER)))
        );
    }

    #[test]
    fn cancelled_detail_only_retires_the_inflight_scene() {
        let mut world = Item::default();
        world.tiles.push(
            serde_json::from_str(
                r#"{"minX":0,"maxX":20,"minZ":-20,"maxZ":0,"near":"a","far":"b","interior":"c"}"#,
            )
            .unwrap(),
        );
        let mut entities = World::new();
        let old = entities.spawn_empty().id();
        let loading = entities.spawn_empty().id();
        let surface = SceneryTile {
            index: 0,
            layer: TileLayer::Far,
        };
        let pending = SceneryTile {
            index: 0,
            layer: TileLayer::Near,
        };
        let choices = |x| {
            let eye = Transform::from_xyz(x, 0., 0.);
            plan(
                &world,
                &default(),
                [eye.translation; 2],
                &eye,
                &Projection::Perspective(default()),
                [(old, &surface, false), (loading, &pending, true)].into_iter(),
            )
        };
        let close = choices(0.);
        assert_eq!(close.jobs.len(), 1, "wait for shell before loading rooms");
        assert_eq!(close.jobs[0].pending, Some(loading));
        assert_eq!(close.jobs[0].prior, Some(old));
        assert!(
            choices(260.).retired.is_empty(),
            "preserve detail hysteresis during loading"
        );
        let far = choices(300.);
        assert_eq!(far.retired, [loading]);
        assert!(far.jobs.is_empty());
        assert_eq!(choices(1000.).retired, [old, loading]);
    }

    #[test]
    fn shared_near_and_far_meshes_stay_resident() {
        let mut world = Item::default();
        world.tiles.push(
            serde_json::from_str(
                r#"{"minX":0,"maxX":5,"minZ":-450,"maxZ":-440,"near":"same","far":"same"}"#,
            )
            .unwrap(),
        );
        let surface = SceneryTile {
            index: 0,
            layer: TileLayer::Near,
        };
        let plan = plan(
            &world,
            &default(),
            [Vec3::ZERO; 2],
            &Transform::IDENTITY,
            &Projection::Perspective(default()),
            [(Entity::PLACEHOLDER, &surface, false)].into_iter(),
        );
        assert!(plan.settled());
    }

    #[test]
    fn interiors_follow_the_eye_and_never_replace_the_surface() {
        let mut world = Item::default();
        world.tiles.push(
            serde_json::from_str(
                r#"{"minX":0,"maxX":50,"minZ":-50,"maxZ":0,"near":"a","far":"b","interior":"c"}"#,
            )
            .unwrap(),
        );
        let mut entities = World::new();
        let surface = entities.spawn_empty().id();
        let rooms = entities.spawn_empty().id();
        let active = [
            (
                surface,
                SceneryTile {
                    index: 0,
                    layer: TileLayer::Near,
                },
            ),
            (
                rooms,
                SceneryTile {
                    index: 0,
                    layer: TileLayer::Interior,
                },
            ),
        ];
        let test = |distance: f32, count| {
            plan(
                &world,
                &default(),
                [Vec3::ZERO; 2],
                &Transform::from_xyz(-distance, 0., 0.),
                &Projection::Perspective(default()),
                active
                    .iter()
                    .take(count)
                    .map(|(id, tile)| (*id, tile, false)),
            )
        };
        assert_eq!(test(0., 0).next(), Some((0, TileLayer::Near, None)));
        assert!(test(43., 1).next().is_none());
        assert_eq!(test(42., 1).next(), Some((0, TileLayer::Interior, None)));
        assert!(test(60., 2).retired.is_empty());
        let left = test(61., 2);
        assert_eq!(left.retired, [rooms]);
        assert!(left.next().is_none());
    }
}
