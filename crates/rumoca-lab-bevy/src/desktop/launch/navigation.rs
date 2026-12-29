use super::{
    Action, Catalog, Picker, Screen,
    live::Runtime,
    overlay::card,
    ui::{FIELD, MINT, MUTED, TEXT, button, label, row},
    view::Subject,
};
use bevy::prelude::*;
use rumoca_lab::actions::Id;

use rumoca_lab::chart::{Projection, STYLE, Symbol, dragged, layer, leader};

mod tracks;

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
    Feedback,
    Inputs,
}

#[derive(Component)]
pub(super) enum Marker {
    Image(rumoca_lab::chart::ChartImage),
    Landmark(&'static rumoca_lab::chart::Landmark),
    Point(Option<usize>),
    Leader(usize),
    Line(Symbol),
    Callout(Symbol),
    Symbol(Symbol),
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

fn traces(chart: &mut ChildSpawnerCommands, symbols: &[Symbol]) {
    let base = Node {
        position_type: PositionType::Absolute,
        ..default()
    };
    for mark in symbols {
        if mark.offset != [0.; 2] {
            chart.spawn((
                Marker::Callout(*mark),
                Node {
                    height: px(2.),
                    ..base.clone()
                },
                BackgroundColor(color(mark.color)),
            ));
            chart.spawn((
                Marker::Symbol(Symbol {
                    offset: [0.; 2],
                    label: "",
                    ..*mark
                }),
                Node {
                    width: px(6.),
                    height: px(6.),
                    border_radius: BorderRadius::MAX,
                    ..base.clone()
                },
                BackgroundColor(color(mark.color)),
            ));
        }
        if mark.from.is_some() || mark.subject {
            chart.spawn((
                Marker::Line(*mark),
                Node {
                    height: px(2.),
                    ..base.clone()
                },
                BackgroundColor(color(mark.color)),
            ));
        }
    }
    for mark in symbols {
        let size = if mark.label.is_empty() { 6. } else { 17. };
        let mut node = chart.spawn((
            Marker::Symbol(*mark),
            Node {
                width: px(size),
                height: px(size),
                align_items: AlignItems::Center,
                justify_content: JustifyContent::Center,
                border_radius: BorderRadius::all(px(4.)),
                ..base.clone()
            },
            BackgroundColor(color(mark.color)),
        ));
        if !mark.label.is_empty() {
            node.with_child(label(mark.label, 12., FIELD));
        }
    }
}

fn backdrop(chart: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog, server: &AssetServer) {
    for (image, file) in c.worlds[s.world].charts.iter().rev() {
        chart.spawn((
            Marker::Image(*image),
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
    if let Some(image) = layer(&c.worlds[s.world].model) {
        for mark in image.landmarks {
            chart
                .spawn((
                    Marker::Landmark(mark),
                    Node {
                        position_type: PositionType::Absolute,
                        width: px(mark.width()),
                        height: px(18.),
                        justify_content: JustifyContent::Center,
                        align_items: AlignItems::Center,
                        border_radius: BorderRadius::all(px(4.)),
                        ..default()
                    },
                    BackgroundColor(FIELD),
                ))
                .with_child(label(mark.label, 13., TEXT));
        }
    }
}

#[derive(Component)]
pub(super) struct ChartArea {
    dragged: bool,
    tag_count: usize,
}

fn chart(
    p: &mut ChildSpawnerCommands,
    s: &Picker,
    c: &Catalog,
    server: &AssetServer,
    runtime: &Runtime,
) {
    let points = &c.worlds[s.world].spawn_points;
    let symbols = runtime
        .controls()
        .map(|panel| panel.symbols())
        .unwrap_or_default();
    let has_overlay = s.formation.is_some() || !symbols.is_empty();
    let show_spawns = !has_overlay || s.overlay.show_spawns;
    let tag_count = s.overlay.chart.tag_count(show_spawns, points.len());
    p.spawn(row()).with_children(|r| {
        let fold = Id::Minimize.widget();
        let title = if s.overlay.map_compact {
            &fold.active_label
        } else {
            &fold.label
        };
        button(r, title, Action::MapCompact, FIELD, TEXT, 30.);
        if has_overlay && !s.overlay.map_compact {
            let (bg, fg) = if show_spawns {
                (MINT, FIELD)
            } else {
                (FIELD, TEXT)
            };
            button(r, STYLE.spawns, Action::MapSpawns, bg, fg, 30.);
        }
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
        ChartArea {
            dragged: false,
            tag_count,
        },
        bevy::ui::RelativeCursorPosition::default(),
        bevy::picking::hover::Hovered::default(),
    ))
    .observe(|_: On<PointerPress>, mut area: Query<&mut ChartArea>| {
        if let Ok(mut area) = area.single_mut() {
            area.dragged = false;
        }
    })
    .observe(plot_point)
    .observe(zoom_map)
    .observe(drag_map)
    .observe(|_: On<PointerDragEnd>, mut s: ResMut<Picker>| s.set_changed())
    .with_children(|chart| {
        backdrop(chart, s, c, server);
        for i in 0..tag_count {
            chart.spawn((
                Marker::Leader(i),
                Node {
                    position_type: PositionType::Absolute,
                    ..default()
                },
                BackgroundColor(TEXT),
            ));
        }
        for i in 0..tag_count {
            marker(chart, Some(i), i == s.point);
        }
        traces(chart, &symbols);
        if let Some(team) = s.formation.and(runtime.team.as_ref()) {
            tracks::mount(chart, team, server);
        } else {
            marker(chart, None, false);
        }
    });
    if s.overlay.map_compact {
        return;
    }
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
    chart_tools(p, &symbols, s.overlay.map_tool);
    if symbols.iter().any(|s| s.tool > 0) {
        p.spawn((label("", 14., MINT), Readout::Feedback));
    }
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
    runtime: &Runtime,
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
            chart(p, s, c, server, runtime);
        }
        if d.sticks {
            p.spawn(label("Control inputs", 14., MUTED));
            p.spawn((label("", 14., TEXT), Readout::Inputs));
        }
    });
}

pub(super) fn compass(pose: &Transform, yaw: f32) -> String {
    let q = pose.rotation * Quat::from_rotation_y(-yaw);
    rumoca_lab::instruments::compass_text(q.x.into(), q.y.into(), q.z.into(), q.w.into())
}

fn position(point: [f32; 3]) -> Vec2 {
    Vec2::new(point[0], point[1])
}

fn projection(s: &Picker, c: &Catalog, here: Vec2, tracks: &[Option<[f32; 2]>]) -> Projection {
    let world = &c.worlds[s.world];
    Projection::with_tracks(
        world
            .spawn_points
            .iter()
            .map(|p| position(p.position).to_array()),
        here.to_array(),
        [WIDTH, HEIGHT],
        s.overlay.chart,
        layer(&world.model),
        tracks,
        s.formation.is_none() || s.overlay.show_spawns,
    )
}

fn chart_pixel(cursor: &bevy::ui::RelativeCursorPosition) -> Option<[f32; 2]> {
    let point = cursor.normalized?;
    cursor
        .cursor_over
        .then(|| ((point + Vec2::splat(0.5)) * Vec2::new(WIDTH, HEIGHT)).to_array())
}

fn zoom_map(
    e: On<PointerScroll>,
    mut s: ResMut<Picker>,
    c: Res<Catalog>,
    runtime: Res<Runtime>,
    poses: Query<&Transform, With<Subject>>,
    grid: Query<&bevy::ui::RelativeCursorPosition, With<ChartArea>>,
) {
    let (Ok(cursor), Ok(pose)) = (grid.single(), poses.single()) else {
        return;
    };
    let Some(pixel) = chart_pixel(cursor) else {
        return;
    };
    let here = Vec2::new(pose.translation.x, -pose.translation.z);
    let map = projection(&s, &c, here, &tracks::positions(&s, &runtime));
    s.overlay.chart.wheel(map, pixel, e.y);
}

fn plot_point(
    e: On<PointerClick>,
    mut s: ResMut<Picker>,
    c: Res<Catalog>,
    poses: Query<&Transform, With<Subject>>,
    grid: Query<(&ChartArea, &bevy::ui::RelativeCursorPosition)>,
    mut runtime: ResMut<Runtime>,
) {
    let tool = s.overlay.map_tool;
    if tool == 0 || e.button != PointerButton::Primary {
        return;
    }
    let (Ok((area, cursor)), Ok(pose)) = (grid.single(), poses.single()) else {
        return;
    };
    let Some(pixel) = chart_pixel(cursor) else {
        return;
    };
    if area.dragged {
        return;
    }
    let here = Vec2::new(pose.translation.x, -pose.translation.z);
    let map = projection(&s, &c, here, &tracks::positions(&s, &runtime));
    let [east, north] = map.unproject(pixel);
    if let Err(err) = runtime.place_point(tool, east.into(), north.into()) {
        warn!("{err}");
    }
    s.overlay.map_tool = 0;
}

fn chart_tools(p: &mut ChildSpawnerCommands, symbols: &[Symbol], active: usize) {
    if !symbols.iter().any(|symbol| symbol.tool > 0) {
        return;
    }
    p.spawn(row()).with_children(|r| {
        for point in symbols.iter().filter(|s| s.tool > 0) {
            let (bg, fg) = if active == point.tool {
                (MINT, FIELD)
            } else {
                (FIELD, TEXT)
            };
            button(
                r,
                point.tool_label,
                Action::MapTool(point.tool),
                bg,
                fg,
                32.,
            );
        }
    });
}

fn drag_map(
    e: On<PointerDrag>,
    mut area: Query<&mut ChartArea>,
    mut s: ResMut<Picker>,
    c: Res<Catalog>,
    runtime: Res<Runtime>,
    poses: Query<&Transform, With<Subject>>,
    scale: Res<UiScale>,
) {
    let Ok(mut area) = area.single_mut() else {
        return;
    };
    if e.button != PointerButton::Primary
        || (!area.dragged && !dragged((e.distance / scale.0).to_array()))
    {
        return;
    };
    let delta = if area.dragged { e.delta } else { e.distance };
    area.dragged = true;
    let Ok(pose) = poses.single() else { return };
    let here = Vec2::new(pose.translation.x, -pose.translation.z);
    let map = projection(&s, &c, here, &tracks::positions(&s, &runtime));
    // Keep the pointer's target mounted until the drag ends.
    s.bypass_change_detection()
        .overlay
        .chart
        .pan(map, (delta / scale.0).to_array());
}

pub(super) fn update(
    s: Res<Picker>,
    c: Res<Catalog>,
    runtime: Res<Runtime>,
    poses: Query<&Transform, With<Subject>>,
    mut readouts: Query<(&Readout, &mut Text)>,
    areas: Query<&ChartArea>,
    mut pieces: tracks::Pieces,
    mut markers: Query<(&Marker, &mut Node, &mut UiTransform)>,
    time: Res<Time<Real>>,
    mut next: Local<f64>,
) {
    if s.screen != Screen::Running || (readouts.is_empty() && areas.is_empty()) {
        return;
    }
    if time.elapsed_secs_f64() < *next && !s.is_changed() {
        return;
    }
    *next = time.elapsed_secs_f64() + f64::from(rumoca_lab::actions::LEGEND.period_ms) / 1000.;
    let Ok(pose) = poses.single() else {
        return;
    };
    let here = Vec2::new(pose.translation.x, -pose.translation.z);
    let points = &c.worlds[s.world].spawn_points;
    let origin = position(points[s.point].position);
    let survey = layer(&c.worlds[s.world].model);
    let tracks = tracks::positions(&s, &runtime);
    let projection = projection(&s, &c, here, &tracks);
    if let Some(team) = s.formation.and(runtime.team.as_ref()) {
        tracks::update(&mut pieces, team, projection, &tracks);
    }
    let tag_count = areas.iter().map(|area| area.tag_count).max().unwrap_or(0);
    let anchors: Vec<_> = points
        .iter()
        .take(tag_count)
        .map(|p| projection.project(position(p.position).to_array()))
        .collect();
    let tags = projection.labels(&anchors);
    let plot = |index: usize| {
        let &[e, n] = runtime.instruments.get(index..)?.first_chunk::<2>()?;
        Some(Vec2::from_array(projection.project([e as f32, n as f32])))
    };
    for (marker, mut node, mut transform) in &mut markers {
        if let Marker::Line(s) | Marker::Symbol(s) | Marker::Callout(s) = *marker {
            if !s.visible(&runtime.instruments) {
                node.display = Display::None;
                continue;
            }
            node.display = Display::Flex;
        }
        let [x, y] = match *marker {
            Marker::Image(l) => {
                if !survey.is_some_and(|layer| {
                    projection
                        .visible_images(layer)
                        .any(|part| part.file == l.file)
                }) {
                    node.display = Display::None;
                    continue;
                }
                node.display = Display::Flex;
                node.width = px((l.east - l.west) / projection.metres_per_pixel);
                node.height = px((l.north - l.south) / projection.metres_per_pixel);
                projection.project([l.west, l.north])
            }
            Marker::Landmark(mark) => {
                let Some([x, y]) = projection.landmark(mark, &tags) else {
                    node.display = Display::None;
                    continue;
                };
                node.display = Display::Flex;
                [x - mark.width() * 0.5, y - 9.]
            }
            Marker::Line(symbol) | Marker::Callout(symbol) => {
                let Some(end) = plot(symbol.index) else {
                    continue;
                };
                let start = if matches!(marker, Marker::Callout(_)) {
                    end + Vec2::from_array(symbol.offset)
                } else {
                    symbol
                        .from
                        .and_then(plot)
                        .unwrap_or_else(|| Vec2::from_array(projection.project(here.to_array())))
                };
                let line = leader(start.to_array(), end.to_array());
                node.width = px(line.length);
                transform.rotation = Rot2::radians(line.angle);
                [line.midX - line.length * 0.5, line.midY - 1.]
            }
            Marker::Symbol(symbol) => {
                let Some(point) = plot(symbol.index) else {
                    continue;
                };
                let radius = if symbol.label.is_empty() { 3. } else { 8.5 };
                (point + Vec2::from_array(symbol.offset) - Vec2::splat(radius)).to_array()
            }
            Marker::Leader(i) => {
                let line = leader(anchors[i], tags[i]);
                node.width = px(line.width);
                node.height = px(line.height);
                [line.left - 1., line.top - 1.]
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
            Readout::Compass => compass(pose, c.entities[s.entity].link_yaw()),
            Readout::Feedback => runtime
                .controls()
                .and_then(|p| {
                    if s.overlay.map_tool > 0 {
                        Some(p.chart_hint().to_owned())
                    } else {
                        p.chart_message(&runtime.instruments)
                    }
                })
                .unwrap_or_default(),
            Readout::Range => format!(
                "{}   ·   {:.0} {}   ·   {:.0} {}",
                STYLE.north,
                leader(origin.to_array(), here.to_array()).rounded,
                STYLE.distance,
                projection.dimensions().rounded,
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
                compass(&direct, 0.),
                compass(&glb, super::super::live::GLB_FORWARD)
            );
        }
    }
}
