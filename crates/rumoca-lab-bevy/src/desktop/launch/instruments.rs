pub(super) mod bars;
pub(super) mod meter;
use super::{
    Action, Picker, Screen,
    live::Runtime,
    overlay::card,
    ui::{CARD, FIELD, MINT, MUTED, TEXT, button, label, row},
    view::Subject,
};
use bevy::prelude::*;
pub(super) use meter::Meter;
use rumoca_lab::actions::{Id, PHASES, RANGES, TIMELINE};
use rumoca_lab::timing::TimingPanel;

#[derive(Component)]
pub(super) enum Display {
    Stats,
    Pose,
    Summary,
    Job,
    Duration(usize),
    Breakdown(usize),
}

fn fps_label(rate: Option<f64>) -> String {
    match rate {
        Some(fps) => format!("{fps:.0} {}", TIMELINE.fps),
        None => format!("— {}", TIMELINE.fps),
    }
}

pub(super) fn fps(root: &mut ChildSpawnerCommands) {
    root.spawn((
        label(fps_label(None), 13., TEXT),
        Display::Stats,
        TextLayout::default().with_no_wrap(),
        Pickable::IGNORE,
        Node {
            padding: UiRect::axes(px(6), px(3)),
            margin: UiRect::right(px(6)),
            border_radius: BorderRadius::all(px(5)),
            ..default()
        },
        BackgroundColor(CARD.with_alpha(0.9)),
    ));
}

fn range_controls(p: &mut ChildSpawnerCommands, s: &Picker) {
    let window = s.overlay.window;
    let range = |ms| {
        RANGES
            .iter()
            .find(|r| r.duration_ms == ms)
            .unwrap_or(&RANGES[0])
    };
    p.spawn(row()).with_children(|r| {
        let bars = format!("{}    {}", TIMELINE.bars, range(window.bars_ms).label);
        button(r, &bars, Action::Bars, FIELD, TEXT, 32.);
        if window.project().live > 0. {
            let hold = format!("{}    {}", TIMELINE.peak, range(window.hold_ms).hold);
            button(r, &hold, Action::Hold, FIELD, TEXT, 32.);
        }
    });
}

fn legend(p: &mut ChildSpawnerCommands) {
    let wrap = Node {
        flex_wrap: FlexWrap::Wrap,
        row_gap: px(3),
        width: percent(100),
        ..default()
    };
    p.spawn(wrap).with_children(|p| {
        for style in PHASES.iter().map(Some).chain([None]) {
            let item = Node {
                align_items: AlignItems::Center,
                width: percent(33.33),
                min_width: px(133),
                column_gap: px(5),
                ..default()
            };
            p.spawn(item).with_children(|p| {
                let patch = Node {
                    width: px(18),
                    height: px(12),
                    flex_shrink: 0.,
                    ..default()
                };
                if let Some(style) = style {
                    p.spawn((patch, bars::Swatch(style.phase)));
                    p.spawn(label(style.label, 11., TEXT));
                } else {
                    p.spawn((patch, BackgroundColor(bars::rgb(TIMELINE.idle_color))));
                    p.spawn(label(TIMELINE.idle, 11., TEXT));
                }
            });
        }
    });
}

#[derive(Component)]
pub(super) struct TimelinePanel;

#[derive(Resource, Default)]
pub(super) struct Offset(Vec2);

pub(super) fn position(
    windows: Query<&Window>,
    offset: Res<Offset>,
    scale: Res<UiScale>,
    mut panels: Query<(&ComputedNode, &mut Node), With<TimelinePanel>>,
) {
    let Ok(window) = windows.single() else { return };
    for (layout, mut node) in &mut panels {
        let size = layout.size() * layout.inverse_scale_factor();
        let panel = TimingPanel {
            viewWidth: (window.width() / scale.0).into(),
            viewHeight: (window.height() / scale.0).into(),
            width: size.x.into(),
            height: size.y.into(),
            left: offset.0.x.into(),
            top: offset.0.y.into(),
            stepX: 0.,
            stepY: 0.,
            docked: 1.,
        }
        .project();
        let delta = Vec2::new(panel.x as f32, panel.y as f32);
        if node.right != px(delta.x) || node.bottom != px(delta.y) {
            node.right = px(delta.x);
            node.bottom = px(delta.y);
        }
    }
}

fn title(p: &mut ChildSpawnerCommands) {
    p.spawn(row()).with_children(|r| {
        r.spawn((
            bevy::picking::hover::Hovered::default(),
            Node {
                flex_grow: 3.,
                height: px(30),
                align_items: AlignItems::Center,
                ..default()
            },
        ))
        .observe(|e: On<PointerDrag>, mut offset: ResMut<Offset>| {
            offset.0 += e.delta;
        })
        .with_child(label(Id::Timeline.widget().label, 16., TEXT));
        button(
            r,
            Id::Close.widget().label,
            Action::Hud(Id::Timeline),
            FIELD,
            TEXT,
            30.,
        );
    });
}

pub(super) fn timeline(root: &mut ChildSpawnerCommands, s: &Picker) {
    let (mut panel, bg, border) = card(TIMELINE.width as f32);
    panel.position_type = PositionType::Absolute;
    panel.right = px(16);
    panel.bottom = px(16);
    panel.row_gap = px(5);
    root.spawn((panel, bg, border, TimelinePanel))
        .with_children(|p| {
            title(p);
            p.spawn((label("", 13., MINT), Display::Summary));
            range_controls(p, s);
            legend(p);
            p.spawn(label(TIMELINE.lane, 14., TEXT));
            p.spawn((label("", 13., MUTED), Display::Duration(0)));
            bars::bar(p, 0);
            p.spawn((label("", 11., MUTED), Display::Breakdown(0)));
            p.spawn((label("", 14., TEXT), Display::Job));
            p.spawn((label("", 13., MUTED), Display::Duration(1)));
            bars::bar(p, 1);
            p.spawn((label("", 11., MUTED), Display::Breakdown(1)));
            p.spawn(row()).with_children(|r| {
                for id in Id::Timeline.children() {
                    button(
                        r,
                        &id.caption(id == Id::Freeze && s.overlay.freeze),
                        Action::Hud(id),
                        FIELD,
                        TEXT,
                        34.,
                    );
                }
            });
        });
}

fn telemetry(pose: &Transform, yaw: f32, position: bool) -> String {
    let heading = super::navigation::compass(pose, yaw);
    if !position {
        return heading;
    }
    let p = pose.translation;
    let position = rumoca_lab::instruments::position_text(p.x.into(), (-p.z).into(), p.y.into());
    format!("{position}   {heading}")
}

pub(super) fn refresh(
    s: Res<Picker>,
    catalog: Res<super::Catalog>,
    runtime: Res<Runtime>,
    meter: Res<Meter>,
    mut displays: Query<(&Display, &mut Text, &mut TextColor)>,
    poses: Query<&Transform, With<Subject>>,
) {
    if s.screen != Screen::Running || (!meter.redraw && !s.is_changed()) {
        return;
    }
    for (what, mut text, mut color) in &mut displays {
        let next = match *what {
            Display::Stats => fps_label(meter.fps),
            Display::Pose => {
                let yaw = catalog.entities[s.entity].link_yaw();
                let pose = poses.single().map_or_else(
                    |_| String::from("—"),
                    |pose| telemetry(pose, yaw, s.active(Id::TelemetryPosition)),
                );
                let mode = runtime.controls().map(|panel| panel.instrument_detail());
                let rpm = s.active(Id::TelemetryMotors).then(|| runtime.motion.detail());
                [Some(pose), mode, rpm]
                    .into_iter()
                    .flatten()
                    .filter(|line| !line.is_empty())
                    .collect::<Vec<_>>()
                    .join("\n")
            }
            Display::Summary => format!(
                "{}  |  {} {} {}",
                meter.pinned.as_ref().unwrap_or(&meter.status),
                TIMELINE.target_hz,
                TIMELINE.fps,
                TIMELINE.target
            ),
            Display::Job => {
                let job = meter.lanes[1];
                let name = &catalog.entities[s.entity].name;
                let seconds = s.overlay.window.project().spanSeconds;
                let report = TIMELINE
                    .misses
                    .replace("{late}", &job.missed.to_string())
                    .replace("{measured}", &job.measured.to_string())
                    .replace("{window}", &seconds.to_string());
                format!("{name} #1   |   {report}")
            }
            Display::Duration(i) => {
                let lane = meter.lanes[i];
                let palette = super::skin::palette(&s);
                color.0 = super::skin::rgb(if lane.late() {
                    palette.highlight
                } else {
                    palette.accent
                });
                lane.timing()
            }
            Display::Breakdown(i) => meter.lanes[i].breakdown(),
        };
        if text.0 != next {
            text.0 = next;
        }
    }
}
