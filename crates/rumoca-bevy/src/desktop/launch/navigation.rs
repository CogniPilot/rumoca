use super::{
    Action, Catalog, Picker, Screen,
    live::Runtime,
    overlay::card,
    ui::{FIELD, MINT, MUTED, TEXT, button, label, row},
    view::Subject,
};
use bevy::prelude::*;
use rumoca_view::actions::Id;

use rumoca_view::chart::{Projection, STYLE, layer};

const WIDTH: f32 = STYLE.width;
const HEIGHT: f32 = STYLE.height;

const fn color(rgb: u32) -> Color {
    Color::srgb_u8((rgb >> 16) as u8, (rgb >> 8) as u8, rgb as u8)
}
const GOLD: Color = color(STYLE.position);

#[derive(Component)]
pub(super) enum Readout {
    Compass,
    Range,
    Inputs,
}

#[derive(Component)]
pub(super) enum Marker {
    Image,
    Point(Option<usize>),
    Leader(usize),
}

fn marker(p: &mut ChildSpawnerCommands, index: Option<usize>, active: bool) {
    let diameter = if index.is_some() {
        STYLE.marker_size
    } else {
        STYLE.position_size
    };
    let mut node = p.spawn((
        Marker::Point(index),
        Node {
            position_type: PositionType::Absolute,
            width: px(diameter),
            height: px(diameter),
            justify_content: JustifyContent::Center,
            align_items: AlignItems::Center,
            border_radius: BorderRadius::all(percent(50)),
            ..default()
        },
        BackgroundColor(if index.is_none() {
            GOLD
        } else if active {
            MINT
        } else {
            MUTED
        }),
    ));
    if let Some(i) = index {
        node.with_child(label((i + 1).to_string(), 12., FIELD));
    }
}

fn chart(p: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog, server: &AssetServer) {
    let points = &c.worlds[s.world].spawn_points;
    p.spawn(row()).with_children(|r| {
        r.spawn(Node {
            flex_grow: 2.,
            ..default()
        })
        .with_child(label(STYLE.north, 15., MINT));
        button(
            r,
            &Id::Close.widget().label,
            Action::Hud(Id::Map),
            FIELD,
            TEXT,
            30.,
        );
    });
    p.spawn((
        Node {
            width: px(WIDTH),
            height: px(HEIGHT),
            overflow: Overflow::clip(),
            ..default()
        },
        BackgroundColor(color(STYLE.water)),
    ))
    .with_children(|chart| {
        if let Some(file) = &c.worlds[s.world].chart {
            chart.spawn((
                Marker::Image,
                ImageNode::new(server.load(file.clone())),
                Node {
                    position_type: PositionType::Absolute,
                    ..default()
                },
            ));
        }
        for i in 1..8 {
            for vertical in [false, true] {
                let mut grid = Node {
                    position_type: PositionType::Absolute,
                    ..default()
                };
                let offset = percent(i as f32 * 12.5);
                if vertical {
                    grid.width = px(1);
                    grid.height = percent(100);
                    grid.left = offset;
                } else {
                    grid.width = percent(100);
                    grid.height = px(1);
                    grid.top = offset;
                }
                chart.spawn((grid, BackgroundColor(MINT.with_alpha(0.11))));
            }
        }
        for i in 0..points.len() {
            chart.spawn((
                Marker::Leader(i),
                Node {
                    position_type: PositionType::Absolute,
                    ..default()
                },
                BackgroundColor(TEXT),
            ));
        }
        for i in 0..points.len() {
            marker(chart, Some(i), i == s.point);
        }
        marker(chart, None, false);
    });
    p.spawn(row()).with_children(|r| {
        let active = |on| if on { (MINT, FIELD) } else { (FIELD, TEXT) };
        let follow = s.overlay.chart.follow;
        for (name, action, (bg, fg)) in [
            ("−", Action::MapZoom(-1), active(false)),
            (STYLE.fit, Action::MapFit, active(s.overlay.chart.fitted())),
            (STYLE.follow, Action::MapFollow, active(follow)),
            ("+", Action::MapZoom(1), active(false)),
        ] {
            button(r, name, action, bg, fg, 34.);
        }
    });
    p.spawn((label("", 14., GOLD), Readout::Range));
    let point = format!("{}   {}  >", s.point + 1, points[s.point].label);
    p.spawn(row()).with_children(|r| {
        button(r, &point, Action::Hud(Id::Spawn), FIELD, TEXT, 32.);
    });
}

pub(super) fn render(
    root: &mut ChildSpawnerCommands,
    s: &Picker,
    c: &Catalog,
    server: &AssetServer,
) {
    let d = &s.overlay;
    if !d.compass && !d.map && !d.sticks {
        return;
    }
    let (mut panel, bg, border) = card(WIDTH + 28.);
    panel.position_type = PositionType::Absolute;
    panel.top = px(16);
    panel.right = px(16);
    root.spawn((panel, bg, border)).with_children(|p| {
        if d.compass {
            p.spawn((label("", 17., MINT), Readout::Compass));
        }
        if d.map {
            chart(p, s, c, server);
        }
        if d.sticks {
            p.spawn(label("Control inputs", 14., MUTED));
            p.spawn((label("", 14., TEXT), Readout::Inputs));
        }
    });
}

pub(super) fn heading(pose: &Transform, yaw: f32) -> f32 {
    let forward = super::live::forward(pose, yaw);
    forward.x.atan2(-forward.z).to_degrees().rem_euclid(360.)
}

fn compass(hdg: f32) -> String {
    let directions = ["N", "NE", "E", "SE", "S", "SW", "W", "NW"];
    let sector = (hdg / 45.).round() as usize % 8;
    format!(
        "{}    |   {:03} deg   |   {}",
        Id::Compass.widget().label,
        hdg.round() as u32 % 360,
        directions[sector]
    )
}

fn position(point: [f32; 3]) -> Vec2 {
    Vec2::new(point[0], point[1])
}

pub(super) fn update(
    s: Res<Picker>,
    c: Res<Catalog>,
    runtime: Res<Runtime>,
    poses: Query<&Transform, With<Subject>>,
    mut readouts: Query<(&Readout, &mut Text)>,
    mut markers: Query<(&Marker, &mut Node)>,
    time: Res<Time<Real>>,
    mut next: Local<f64>,
) {
    if s.screen != Screen::Running || readouts.is_empty() {
        return;
    }
    if time.elapsed_secs_f64() < *next && !s.is_changed() {
        return;
    }
    *next = time.elapsed_secs_f64() + 0.08;
    let Ok(pose) = poses.single() else {
        return;
    };
    let here = Vec2::new(pose.translation.x, -pose.translation.z);
    let points = &c.worlds[s.world].spawn_points;
    let origin = position(points[s.point].position);
    let hdg = heading(pose, c.entities[s.entity].link_yaw());
    let image = layer(&c.worlds[s.world].model);
    let projection = Projection::new(
        points.iter().map(|p| position(p.position).to_array()),
        here.to_array(),
        [WIDTH, HEIGHT],
        s.overlay.chart,
        image,
    );
    let anchors: Vec<_> = points
        .iter()
        .map(|p| projection.project(position(p.position).to_array()))
        .collect();
    let tags = rumoca_view::chart::labels(&anchors, [WIDTH, HEIGHT]);
    for (marker, mut node) in &mut markers {
        let [x, y] = match *marker {
            Marker::Image => {
                let Some(l) = image else {
                    continue;
                };
                node.width = px((l.east - l.west) / projection.metres_per_pixel);
                node.height = px((l.north - l.south) / projection.metres_per_pixel);
                projection.project([l.west, l.north])
            }
            Marker::Leader(i) => {
                let [x, y] = anchors[i];
                let [u, v] = tags[i];
                node.width = px((x - u).abs().max(2.));
                node.height = px((y - v).abs().max(2.));
                [x.min(u) - 1., y.min(v) - 1.]
            }
            Marker::Point(Some(i)) => tags[i].map(|c| c - STYLE.marker_size * 0.5),
            Marker::Point(None) => projection
                .project(here.to_array())
                .map(|c| c - STYLE.position_size * 0.5),
        };
        node.left = px(x);
        node.top = px(y);
    }
    for (readout, mut text) in &mut readouts {
        let next = match readout {
            Readout::Compass => compass(hdg),
            Readout::Range => format!(
                "{:.0} {}   ·   {:.0} {}",
                here.distance(origin),
                STYLE.distance,
                projection.extent(),
                STYLE.extent
            ),
            Readout::Inputs => runtime.controls().map_or_else(String::new, |p| {
                p.inputs()
                    .iter()
                    .map(|(name, value)| format!("{name}  {value:.2}"))
                    .collect::<Vec<_>>()
                    .join("\n")
            }),
        };
        if text.0 != next {
            text.0 = next;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn glb_and_body_axes_show_the_same_bearing() {
        for degrees in [0_f32, 90., 182., 359.] {
            let yaw = std::f32::consts::FRAC_PI_2 - degrees.to_radians();
            let direct = Transform::from_rotation(Quat::from_rotation_y(yaw));
            let glb = Transform::from_rotation(Quat::from_rotation_y(
                yaw + super::super::live::GLB_FORWARD,
            ));
            assert_eq!(
                compass(heading(&direct, 0.)),
                compass(heading(&glb, super::super::live::GLB_FORWARD))
            );
        }
    }
}
