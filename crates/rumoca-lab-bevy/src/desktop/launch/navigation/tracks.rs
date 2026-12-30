//! Formation chart nodes retain their seat identity when the camera changes focus.
use super::{
    FIELD, GOLD, HEIGHT, Marker, Picker, Projection, Runtime, WIDTH, color, label, leader,
};
use crate::launch::{live::body_pose, session::formation::Snapshot};
use bevy::{
    asset::RenderAssetUsages,
    prelude::*,
    render::render_resource::{Extent3d, TextureDimension, TextureFormat},
};
use rumoca_lab::{
    chart::track_labels,
    deck::{TRACK_COLORS, TRACK_LABEL, TRACK_SILHOUETTE, TRACK_SYMBOL},
    instruments::body_bearing,
};

type Point = [f32; 2];

pub(super) fn positions(s: &Picker, runtime: &Runtime) -> Vec<Option<Point>> {
    if !s.overlay.map {
        return Vec::new();
    }
    s.formation
        .and(runtime.team.as_ref())
        .map_or_else(Vec::new, locations)
}

fn locations(team: &Snapshot) -> Vec<Option<Point>> {
    team.planes
        .iter()
        .zip(team.arena.pilots())
        .map(|(plane, pilot)| {
            (pilot.health > 0).then_some([plane.pose[0] as f32, plane.pose[1] as f32])
        })
        .collect()
}

// Rasterize the deck's normalized polygon once for all tints and rotations on this chart.
fn silhouette() -> Image {
    let vertices = TRACK_SILHOUETTE.iter().copied();
    let edges = vertices.clone().zip(vertices.cycle().skip(1));
    let size = (TRACK_SYMBOL * 4.).ceil() as u32;
    let coordinate = |i| (i as f32 + 0.5) / size as f32;
    let mut data = Vec::with_capacity((4 * size * size) as usize);
    for y in (0..size).map(coordinate) {
        for x in (0..size).map(coordinate) {
            let inside = edges.clone().fold(false, |inside, ([ax, ay], [bx, by])| {
                inside ^ ((ay > y) != (by > y) && x < ax + (bx - ax) * (y - ay) / (by - ay))
            });
            data.extend([255, 255, 255, if inside { 255 } else { 0 }]);
        }
    }
    Image::new(
        Extent3d {
            width: size,
            height: size,
            depth_or_array_layers: 1,
        },
        TextureDimension::D2,
        data,
        TextureFormat::Rgba8UnormSrgb,
        RenderAssetUsages::default(),
    )
}

enum Part {
    Line,
    Icon,
    Name,
}

#[derive(Component)]
pub(in crate::launch) struct Track(usize, Part);

pub(super) fn mount(chart: &mut ChildSpawnerCommands, team: &Snapshot, server: &AssetServer) {
    spawn(chart, team, &server.add(silhouette()));
}

fn spawn(chart: &mut ChildSpawnerCommands, team: &Snapshot, icon: &Handle<Image>) {
    let frame = |[width, height]: Point, radius| Node {
        display: Display::None,
        position_type: PositionType::Absolute,
        width: px(width),
        height: px(height),
        border_radius: BorderRadius::all(radius),
        justify_content: JustifyContent::Center,
        align_items: AlignItems::Center,
        ..default()
    };
    for (i, (plane, pilot)) in team.planes.iter().zip(team.arena.pilots()).enumerate() {
        let tint = TRACK_COLORS
            .iter()
            .find(|(id, _)| *id == pilot.team)
            .map_or(super::TEXT, |&(_, rgb)| color(rgb));
        chart.spawn((
            Track(i, Part::Line),
            frame([0., 2.], px(0.)),
            BackgroundColor(tint),
            ZIndex(1),
        ));
        chart.spawn((
            Track(i, Part::Icon),
            frame([TRACK_SYMBOL; 2], percent(50)),
            ImageNode::new(icon.clone()).with_color(tint),
            Outline::new(px(1.5), px(2.), Color::NONE),
            ZIndex(2),
        ));
        chart
            .spawn((
                Track(i, Part::Name),
                frame(TRACK_LABEL, px(3.)),
                BackgroundColor(FIELD),
                Outline::new(px(1.5), px(0.), Color::NONE),
                ZIndex(2),
            ))
            .with_child(label(&plane.name, 12., tint));
    }
}

pub(in crate::launch) type Pieces<'w, 's> = Query<
    'w,
    's,
    (
        &'static Track,
        &'static mut Node,
        &'static mut UiTransform,
        Option<&'static mut Outline>,
        &'static mut ZIndex,
    ),
    Without<Marker>,
>;

pub(super) fn update(
    pieces: &mut Pieces,
    team: &Snapshot,
    projection: Projection,
    tracks: &[Option<Point>],
) {
    if pieces.is_empty() {
        return;
    }
    let points: Vec<_> = tracks
        .iter()
        .map(|p| p.map(|p| projection.project(p)))
        .collect();
    let captions = track_labels(&points, [WIDTH, HEIGHT]);
    for (Track(i, part), mut node, mut transform, outline, mut z) in pieces {
        node.display = Display::None;
        let (Some(&Some(point)), Some(&Some(caption))) = (points.get(*i), captions.get(*i)) else {
            continue;
        };
        let [x, y] = match part {
            Part::Line => {
                let line = leader(point, caption);
                node.width = px(line.length);
                transform.rotation = Rot2::radians(line.angle);
                [line.midX - line.length * 0.5, line.midY - 1.]
            }
            Part::Icon => {
                let Some(angle) = bearing(&team.planes[*i].pose) else {
                    continue;
                };
                transform.rotation = Rot2::degrees(angle);
                point.map(|v| v - TRACK_SYMBOL * 0.5)
            }
            Part::Name => [
                caption[0] - TRACK_LABEL[0] * 0.5,
                caption[1] - TRACK_LABEL[1] * 0.5,
            ],
        };
        if let Some(mut outline) = outline {
            outline.color = if team.focus == *i { GOLD } else { Color::NONE };
            z.0 = if team.focus == *i { 3 } else { 2 };
        }
        node.display = Display::Flex;
        node.left = px(x);
        node.top = px(y);
    }
}

fn bearing(pose: &[f64; 7]) -> Option<f32> {
    let q = body_pose(pose).ok()?.rotation;
    body_bearing(q.x.into(), q.y.into(), q.z.into(), q.w.into()).map(|deg| deg as f32)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::launch::session::formation::Airframe;
    use bevy::ecs::system::SystemState;
    use rumoca_lab::traffic::arena::{Aircraft, Arena};

    #[test]
    fn chart_tracks_follow_the_focus_and_keep_the_surviving_seat() {
        let plane = |east, name: &str| Airframe {
            name: name.into(),
            body: default(),
            terrain_alert: false,
            pose: [east, 25., 10., 1., 0., 0., 0.],
            links: vec![],
            flow: vec![],
        };
        let planes = vec![plane(-800., "One"), plane(800., "Two")];
        let mut team = Snapshot::new(Arena::new(&[1, 2], true).unwrap(), planes, 0, None);
        let mut world = World::new();
        world
            .commands()
            .spawn_empty()
            .with_children(|chart| spawn(chart, &team, &default()));
        world.flush();
        let mut state = SystemState::<Pieces>::new(&mut world);
        let mut draw = |world: &mut World, team: &Snapshot| {
            let tracks = locations(team);
            let here = tracks[team.focus].unwrap();
            let map = Projection::with_tracks(
                std::iter::empty(),
                here,
                [WIDTH, HEIGHT],
                default(),
                None,
                &tracks,
                false,
            );
            update(&mut state.get_mut(world).unwrap(), team, map, &tracks);
        };
        draw(&mut world, &team);
        let mut nodes = world.query::<(&Track, &Node, Option<&Outline>, &UiTransform, &ZIndex)>();
        assert_eq!(
            nodes
                .iter(&world)
                .filter(|(_, n, ..)| n.display == Display::Flex)
                .count(),
            6
        );
        let crashed = Aircraft {
            crashed: true,
            ..default()
        };
        team.arena.advance(0.04, &[crashed, default()]).unwrap();
        team.focus = 1;
        assert_eq!(locations(&team), vec![None, Some([800., 25.])]);
        draw(&mut world, &team);
        assert_eq!(nodes.iter(&world).count(), 6);
        for (Track(i, part), node, outline, transform, z) in nodes.iter(&world) {
            assert_eq!(node.display == Display::Flex, *i == 1);
            if matches!(part, Part::Line) {
                assert_eq!(z.0, 1);
            }
            if *i == 1 && matches!(part, Part::Icon) {
                assert_eq!(node.left, px((WIDTH - TRACK_SYMBOL) * 0.5));
                assert_eq!(outline.unwrap().color, GOLD);
                assert_eq!(transform.rotation, Rot2::degrees(90.));
            }
        }
    }
}
