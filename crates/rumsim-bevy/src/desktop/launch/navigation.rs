use super::{
    Action, Catalog, Picker, Screen,
    live::Runtime,
    overlay::card,
    ui::{FIELD, MINT, MUTED, TEXT, button, label, row},
    view::Subject,
};
use bevy::prelude::*;
use rumsim_bevy::hud::Id;

const GOLD: Color = Color::srgb_u8(255, 191, 94);
const WIDTH: f32 = 262.;
const HEIGHT: f32 = 162.;

#[derive(Component)]
pub(super) enum Readout {
    Compass,
    Range,
    Inputs,
}

#[derive(Component)]
pub(super) struct Marker(Option<usize>);

fn marker(p: &mut ChildSpawnerCommands, index: Option<usize>, active: bool) {
    let diameter = if index.is_some() { 18. } else { 9. };
    let mut node = p.spawn((
        Marker(index),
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

fn chart(p: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog) {
    let points = &c.worlds[s.world].spawn_points;
    p.spawn(row()).with_children(|r| {
        r.spawn(Node {
            flex_grow: 2.,
            ..default()
        })
        .with_child(label("North up", 15., MINT));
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
        BackgroundColor(FIELD),
    ))
    .with_children(|chart| {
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
            marker(chart, Some(i), i == s.point);
        }
        marker(chart, None, false);
    });
    p.spawn((label("", 14., GOLD), Readout::Range));
    let point = format!("{}   {}  >", s.point + 1, points[s.point].label);
    p.spawn(row()).with_children(|r| {
        button(r, &point, Action::Hud(Id::Spawn), FIELD, TEXT, 32.);
    });
}

pub(super) fn render(root: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog) {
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
            chart(p, s, c);
        }
        if d.sticks {
            p.spawn(label("Control inputs", 14., MUTED));
            p.spawn((label("", 14., TEXT), Readout::Inputs));
        }
    });
}

pub(super) fn heading(pose: &Transform, linked: bool) -> f32 {
    let forward = pose.rotation * if linked { Vec3::NEG_Z } else { Vec3::X };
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
    Vec2::new(point[0], -point[1])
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
    let here = Vec2::new(pose.translation.x, pose.translation.z);
    let points = &c.worlds[s.world].spawn_points;
    let origin = position(points[s.point].position);
    let hdg = heading(pose, !c.entities[s.entity].links.is_empty());
    let mut lo = here;
    let mut hi = here;
    for p in points {
        let pos = position(p.position);
        lo = lo.min(pos);
        hi = hi.max(pos);
    }
    let center = (lo + hi) * 0.5;
    let size = Vec2::new(WIDTH, HEIGHT);
    let scale = ((hi - lo) / (size - Vec2::splat(32.)))
        .max_element()
        .max(0.1);
    for (marker, mut node) in &mut markers {
        let pos = marker.0.map_or(here, |i| position(points[i].position));
        let r = if marker.0.is_some() { 9. } else { 4.5 };
        let offset = (pos - center) / scale + size * 0.5 - Vec2::splat(r);
        node.left = px(offset.x);
        node.top = px(offset.y);
    }
    for (readout, mut text) in &mut readouts {
        let next = match readout {
            Readout::Compass => compass(hdg),
            Readout::Range => format!(
                "{:.0} m from spawn   /   {:.0} m wide",
                here.distance(origin),
                WIDTH * scale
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
                compass(heading(&direct, false)),
                compass(heading(&glb, true))
            );
        }
    }
}
