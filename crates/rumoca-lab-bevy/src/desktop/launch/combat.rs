//! Native presentation of the committed air match. The focus owns the
//! existing local subject so cameras, animated links and instruments follow it.
use super::{
    Catalog, Picker, Screen,
    live::{self, LinkPoses, Runtime},
    session::formation::Snapshot,
    view::{self, Subject},
};
use bevy::prelude::*;
use serde::Deserialize;

mod camera;
mod equipment;
pub(super) mod visor;

#[derive(Default, Deserialize)]
#[serde(default)]
pub struct DamagePart {
    pub nodes: Vec<String>,
}

#[derive(Component)]
struct Participant(usize);

#[derive(Component)]
struct Section {
    owner: Entity,
    index: usize,
}

pub(super) fn register(app: &mut App) {
    app.add_systems(
        Update,
        (camera::update, super::volumes::vibrate)
            .chain()
            .after(super::view::navigate)
            .before(super::view::stream_tiles),
    );
    app.add_systems(Update, aircraft.after(live::drive).before(live::move_links));
    app.add_systems(
        Update,
        (bind, sections, equipment::draw)
            .chain()
            .after(live::move_links),
    );
}

fn members<'a>(s: &Picker, runtime: &'a Runtime) -> Option<&'a Snapshot> {
    if s.screen != Screen::Running || s.formation.is_none() {
        return None;
    }
    runtime.team.as_ref()
}

fn aircraft(
    mut commands: Commands,
    c: Res<Catalog>,
    s: Res<Picker>,
    server: Res<AssetServer>,
    runtime: Res<Runtime>,
    mut next_links: Local<LinkPoses>,
    mut planes: Query<(
        Entity,
        &Participant,
        &mut Transform,
        &mut LinkPoses,
        &mut Visibility,
    )>,
) {
    let Some(team) = members(&s, &runtime) else {
        for (id, ..) in &planes {
            commands.entity(id).try_despawn();
        }
        return;
    };
    let item = &c.entities[s.entity];
    let yaw = item.link_yaw();
    let mut present = 0_u16;
    for (id, subject, mut t, links, mut visibility) in &mut planes {
        let i = subject.0;
        let Some(body) = team.planes.get(i) else {
            commands.entity(id).try_despawn();
            continue;
        };
        present |= 1 << i;
        if i == team.focus || team.arena.pilots()[i].health == 0 {
            visibility.set_if_neq(Visibility::Hidden);
            continue;
        }
        if !runtime.team_changed
            && !t.is_changed()
            && !links.is_changed()
            && *visibility == Visibility::Inherited
        {
            continue;
        }
        if let Ok(root) = live::asset_pose(&body.pose, yaw) {
            t.set_if_neq(root);
            next_links.0.clear();
            for row in &body.links {
                if let Ok(part) = live::asset_pose(row, yaw) {
                    next_links.0.push(live::relative_pose(&root, part));
                }
            }
            next_links.commit(links);
            visibility.set_if_neq(Visibility::Inherited);
        }
    }
    for (i, plane) in team.planes.iter().enumerate() {
        if i == team.focus || present & (1 << i) != 0 || team.arena.pilots()[i].health == 0 {
            continue;
        }
        let Ok(root) = live::asset_pose(&plane.pose, yaw) else {
            continue;
        };
        let mut owner = commands.spawn((
            Participant(i),
            root,
            LinkPoses::default(),
            Visibility::Hidden,
        ));
        view::attach_model(&mut owner, item, &server);
    }
}

fn bind(
    mut commands: Commands,
    c: Res<Catalog>,
    s: Res<Picker>,
    nodes: Query<(Entity, &Name), Added<Name>>,
    parents: Query<&ChildOf>,
    roots: Query<(), With<LinkPoses>>,
) {
    if s.formation.is_none() {
        return;
    }
    let parts = &c.entities[s.entity].damage_parts;
    for (entity, name) in &nodes {
        if let Some(index) = parts
            .iter()
            .position(|part| part.nodes.iter().any(|n| n == name.as_str()))
            && let Some(owner) = parents.iter_ancestors(entity).find(|e| roots.contains(*e))
        {
            commands.entity(entity).insert(Section { owner, index });
        }
    }
}

fn sections(
    s: Res<Picker>,
    runtime: Res<Runtime>,
    owners: Query<Option<&Participant>, Or<(With<Subject>, With<Participant>)>>,
    mut parts: Query<(&Section, &mut Visibility)>,
) {
    let Some(team) = members(&s, &runtime) else {
        return;
    };
    for (part, mut visible) in &mut parts {
        let Ok(owner) = owners.get(part.owner) else {
            continue;
        };
        let seat = owner.map_or(team.focus, |p| p.0);
        let lost = team
            .arena
            .pilots()
            .get(seat)
            .and_then(|p| p.components.get(part.index))
            == Some(&0);
        let desired = if lost {
            Visibility::Hidden
        } else {
            Visibility::Inherited
        };
        visible.set_if_neq(desired);
    }
}

pub(super) fn enu([e, n, u]: [f64; 3]) -> Vec3 {
    Vec3::new(e as f32, u as f32, -(n as f32))
}
