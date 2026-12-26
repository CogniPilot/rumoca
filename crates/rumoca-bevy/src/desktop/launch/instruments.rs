pub(super) mod bars;
pub(super) mod meter;
use super::{
    Action, Picker, Screen,
    live::Runtime,
    overlay::card,
    ui::{FIELD, MINT, MUTED, TEXT, button, label, row},
    view::Subject,
};
use bevy::prelude::*;
pub(super) use meter::Meter;
use rumoca_view::actions::{Id, PHASES, RANGES, TIMELINE};

#[derive(Component)]
pub(super) enum Display {
    Stats,
    Pose,
    Summary,
    Job,
    Duration(usize),
    Breakdown(usize),
}

pub(super) fn readouts(p: &mut ChildSpawnerCommands, s: &Picker) {
    if s.overlay.preferences.telemetry {
        p.spawn((label("", 14., TEXT), Display::Pose));
    }
    if s.overlay.preferences.stats {
        p.spawn((label("", 14., MUTED), Display::Stats));
    }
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
        if window.bars_ms == 0 {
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
        let room = (Vec2::new(window.width(), window.height()) / scale.0 - size - Vec2::splat(10.))
            .max(Vec2::ZERO);
        let base = if window.width() / scale.0 < 980. {
            Vec2::new(12., 76.)
        } else {
            Vec2::splat(16.)
        };
        let delta = (base - offset.0).clamp(Vec2::ZERO, room);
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

fn telemetry(pose: &Transform) -> String {
    let p = pose.translation;
    let forward = pose.rotation * Vec3::X;
    let hdg = forward.x.atan2(-forward.z).to_degrees().rem_euclid(360.);
    format!(
        "East {:.1} m   North {:.1} m\nUp {:.1} m   Heading {:03.0} deg",
        p.x, -p.z, p.y, hdg
    )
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
            Display::Stats => meter.status.clone(),
            Display::Pose => {
                let mut detail = poses.single().map_or_else(|_| String::new(), telemetry);
                let rpm = runtime.motion.detail();
                if !rpm.is_empty() {
                    detail.push('\n');
                    detail.push_str(&rpm);
                }
                detail
            }
            Display::Summary => format!(
                "{}  |  {} FPS target",
                meter.pinned.as_ref().unwrap_or(&meter.status),
                TIMELINE.target_hz
            ),
            Display::Job => {
                let job = meter.lanes[1];
                let name = &catalog.entities[s.entity].name;
                let seconds = s.overlay.window.span_ms() / 1000;
                format!(
                    "{name} #1   |   {}/{} over   |   {seconds} s",
                    job.missed, job.measured
                )
            }
            Display::Duration(i) => {
                let lane = meter.lanes[i];
                color.0 = if lane.late() {
                    Color::srgb_u8(255, 220, 118)
                } else {
                    MINT
                };
                lane.timing()
            }
            Display::Breakdown(i) => meter.lanes[i].breakdown(),
        };
        if text.0 != next {
            text.0 = next;
        }
    }
}
