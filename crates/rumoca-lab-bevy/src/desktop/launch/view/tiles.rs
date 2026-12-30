//! Project the current camera and residency into the Modelica scenery rules.
use super::SceneryTile;
use crate::launch::catalog::{Item, Tile};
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
    tile_envelope,
    f32,
    [minX, maxX, minZ, maxZ],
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

fn distance(tile: &Tile, point: Vec3) -> f32 {
    tile_footprint::project(
        tile.min_x, tile.max_x, tile.min_z, tile.max_z, point.x, point.z,
    )
    .distance
}

fn bounds(tile: &Tile) -> Aabb {
    let b = tile_envelope::project(tile.min_x, tile.max_x, tile.min_z, tile.max_z);
    Aabb::from_min_max(
        Vec3::new(b.lowX, b.lowY, b.lowZ),
        Vec3::new(b.highX, b.highY, b.highZ),
    )
}

pub(in crate::launch) struct Plan {
    pub retired: Vec<Entity>,
    pub next: Option<(usize, bool, Option<Entity>)>,
}

pub(in crate::launch) fn plan<'a>(
    world: &Item,
    center: Vec3,
    camera: &Transform,
    projection: &Projection,
    active: impl Iterator<Item = (Entity, &'a SceneryTile)>,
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
    let mut loaded: BTreeMap<_, _> = active
        .map(|(entity, tile)| (tile.index, (entity, tile.near)))
        .collect();
    let mut next = None;
    let mut priority = f32::INFINITY;
    for (index, tile) in world.tiles.iter().enumerate() {
        let resident = loaded.get(&index).copied();
        let focus = distance(tile, center);
        let eye = distance(tile, camera.translation);
        let present = f32::from(resident.is_some());
        let choice = tile_choice::project(
            focus,
            eye,
            focus,
            profile.nearRange,
            profile.farRange,
            present,
            f32::from(resident.is_some_and(|(_, near)| near)),
            present,
            profile.high,
        );
        if choice.visible == 0. {
            continue;
        }
        loaded.remove(&index);
        let near = choice.detailed > 0.;
        if resident.is_some_and(|(_, current)| current == near)
            || choice.priority >= priority
            || frustum
                .as_ref()
                .is_some_and(|f| !f.intersects_obb_identity(&bounds(tile)))
        {
            continue;
        }
        priority = choice.priority;
        next = Some((index, near, resident.map(|(entity, _)| entity)));
    }
    Plan {
        retired: loaded.into_values().map(|(entity, _)| entity).collect(),
        next,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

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
                Vec3::ZERO,
                &camera,
                &projection,
                active.iter().map(|(id, tile)| (*id, tile)),
            )
        };
        assert_eq!(test(Transform::IDENTITY, &[]).next, Some((0, true, None)));
        let current = [(
            Entity::PLACEHOLDER,
            SceneryTile {
                index: 0,
                near: true,
            },
        )];
        let turn = Transform::from_rotation(Quat::from_rotation_y(std::f32::consts::PI));
        assert!(test(turn, &[]).next.is_none());
        assert!(test(turn, &current).retired.is_empty());
        let high = test(Transform::from_xyz(0., 121., 0.), &current);
        assert!(high.retired.is_empty());
        assert_eq!(high.next, Some((0, false, Some(Entity::PLACEHOLDER))));
    }
}
