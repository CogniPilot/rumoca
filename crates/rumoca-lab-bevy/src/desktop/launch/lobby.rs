use super::{
    Action, Catalog, Picker, Screen,
    live::{LinkPoses, Runtime, glb_pose, relative_pose},
    ui::*,
    view,
};
use bevy::prelude::*;
use rumoca_lab_bevy::multiplayer::{
    Directory, DirectoryState, Network, Pose, Room, RoomState, Timeline, profile,
};
use std::{collections::BTreeSet, time::Instant};

#[derive(Resource, Default)]
pub struct Browser {
    directory: Option<Directory>,
    state: DirectoryState,
    error: Option<String>,
}

#[derive(Resource, Default)]
pub struct Online {
    room: Option<Room>,
    state: RoomState,
}

#[derive(Component)]
pub struct Connection;

#[derive(Component)]
pub struct Remote(String);

pub fn supported(p: &Picker, c: &Catalog) -> Option<String> {
    let world = c.worlds[p.world].id.to_ascii_lowercase();
    let entity = &c.entities[p.entity];
    let spec = profile(&world)?;
    (spec.entity == entity.id && spec.max_links == entity.links.len()).then_some(world)
}

pub fn select(s: &mut Picker, c: &Catalog) {
    if supported(s, c).is_none() {
        let Some((world, entity)) = c.worlds.iter().enumerate().find_map(|(i, w)| {
            let spec = profile(&w.id.to_ascii_lowercase())?;
            c.entities
                .iter()
                .position(|e| e.id == spec.entity && e.links.len() == spec.max_links)
                .map(|j| (i, j))
        }) else {
            return;
        };
        s.world = world;
        s.entity = entity;
        s.explicit_point = false;
        s.point = c.worlds[world].preferred_point(&c.entities[entity], None);
    }
    s.screen = Screen::Rooms;
}

pub fn discover(s: Res<Picker>, c: Res<Catalog>, mut browser: ResMut<Browser>) {
    if s.screen != Screen::Rooms {
        if browser.directory.is_some() || browser.error.is_some() {
            *browser = Browser::default();
        }
        return;
    }
    if let Some(dir) = browser.bypass_change_detection().directory.as_mut() {
        if let Some(next) = dir.latest() {
            browser.state = next;
        }
    } else if browser.error.is_none()
        && let Some(world) = supported(&s, &c)
    {
        match Network::load(c.host.network.as_deref())
            .and_then(|network| Directory::browse(network, &world))
        {
            Ok(dir) => browser.directory = Some(dir),
            Err(e) => browser.error = Some(e.to_string()),
        }
    }
}

pub fn list(p: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog, b: &Browser) {
    let Some(world) = supported(s, c) else { return };
    let Some(spec) = profile(&world) else { return };
    p.spawn(label(
        format!(
            "{}   |   {}",
            c.worlds[s.world].name, c.entities[s.entity].name
        ),
        26.,
        TEXT,
    ));
    let status = if b.state.online {
        "Public rooms"
    } else {
        "Connecting to directory..."
    };
    p.spawn(label(b.error.as_deref().unwrap_or(status), 15., MUTED));
    let mut ids = BTreeSet::from([1, 2, 3, s.fleet.unwrap_or(1)]);
    ids.extend(b.state.listings.iter().map(|v| v.fleet));
    for fleet in ids.iter().take(8) {
        let listing = b.state.listings.iter().find(|v| v.fleet == *fleet);
        let count = listing.map_or(0, |v| v.count);
        let caption = if count > 0 {
            format!("{count} / 10")
        } else {
            "Start room".into()
        };
        let title = format!("Public room {fleet}    |    {caption}");
        if listing.is_some_and(|v| v.protocol != spec.protocol || v.count == 10) {
            p.spawn(label(
                format!("Public room {fleet}    |    Full or incompatible"),
                16.,
                MUTED,
            ));
        } else {
            p.spawn(row()).with_children(|r| {
                button(
                    r,
                    &title,
                    Action::Join(*fleet),
                    if Some(*fleet) == s.fleet {
                        SELECT
                    } else {
                        FIELD
                    },
                    TEXT,
                    40.,
                )
            });
        }
    }
    p.spawn(row())
        .with_children(|r| button(r, "Back", Action::Back, BASE, TEXT, 38.));
}

fn blend(a: &Pose, b: &Pose, fraction: f32) -> Option<Transform> {
    let from = glb_pose(a).ok()?;
    let to = glb_pose(b).ok()?;
    Some(
        Transform::from_translation(from.translation.lerp(to.translation, fraction))
            .with_rotation(from.rotation.slerp(to.rotation, fraction)),
    )
}

fn transforms(track: &Timeline, now: Instant) -> Option<(Transform, LinkPoses)> {
    let (left, right, t) = track.at(now)?;
    let body = blend(&left.pose, &right.pose, t)?;
    let links = left
        .links
        .iter()
        .zip(&right.links)
        .map(|(a, b)| Some(relative_pose(&body, blend(a, b, t)?)))
        .collect::<Option<Vec<_>>>()?;
    Some((body, LinkPoses(links)))
}

pub fn play(
    mut commands: Commands,
    s: Res<Picker>,
    c: Res<Catalog>,
    mut online: ResMut<Online>,
    mut local: ResMut<Runtime>,
    server: Res<AssetServer>,
    mut connection: Query<&mut Text, With<Connection>>,
    mut remotes: Query<(Entity, &Remote, &mut Transform, &mut LinkPoses)>,
) {
    let Some(fleet) = s.fleet.filter(|_| s.screen == Screen::Running) else {
        if online.room.is_some() || online.state.error.is_some() {
            *online = Online::default();
        }
        return;
    };
    if online.room.is_none()
        && online.state.error.is_none()
        && let Some(world) = supported(&s, &c)
    {
        match Network::load(c.host.network.as_deref())
            .and_then(|network| Room::join(network, &world, fleet))
        {
            Ok(room) => online.room = Some(room),
            Err(e) => online.state.error = Some(e.to_string()),
        }
    }
    if let Some(room) = &mut online.room {
        if let Some((root, links)) = local.frame.take() {
            room.publish(0, root, links);
        }
        if let Some(next) = room.changes() {
            if next.peers.len() != online.state.peers.len() {
                info!("Room {fleet} | {}", next.status());
            }
            online.state = next;
        }
    }
    if let Ok(mut text) = connection.single_mut() {
        let label = format!("Room {fleet}  |  {}", online.state.status());
        if text.0 != label {
            text.0 = label;
        }
    }
    let now = Instant::now();
    let mut visible = BTreeSet::new();
    for (entity, id, mut body, mut links) in &mut remotes {
        if let Some((root, parts)) = online
            .state
            .peers
            .get(&id.0)
            .and_then(|t| transforms(t, now))
        {
            *body = root;
            *links = parts;
            visible.insert(id.0.as_str());
        } else {
            commands.entity(entity).despawn();
        }
    }
    for (peer, track) in &online.state.peers {
        if visible.contains(peer.as_str()) {
            continue;
        }
        if let Some((body, links)) = transforms(track, now) {
            let mut other = commands.spawn((
                view::Content,
                Remote(peer.clone()),
                body,
                links,
                Visibility::Inherited,
            ));
            view::attach_model(&mut other, &c.entities[s.entity], &server);
            info!(
                "Presenting peer at {} with {} links",
                body.translation,
                c.entities[s.entity].links.len()
            );
        }
    }
}
