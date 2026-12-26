use super::{
    Action, Picker, Screen,
    live::Runtime,
    overlay::card,
    ui::{FIELD, MINT, MUTED, TEXT, button, label, row},
    view::Subject,
};
use bevy::prelude::*;
use rumoca_view::actions::Id;
use std::collections::VecDeque;

const COLUMNS: usize = 40;
const SAMPLE: f64 = 0.25;

#[derive(Default, Resource)]
pub(super) struct Meter {
    clear: u32,
    seconds: f64,
    start: f64,
    frames: usize,
    worst_ms: f64,
    history: VecDeque<f64>,
    status: String,
}

impl Meter {
    fn sample(&mut self, dt: f64, t: f64, freeze: bool) {
        self.frames += 1;
        self.seconds += dt;
        self.worst_ms = self.worst_ms.max(dt * 1000.);
        if self.seconds < SAMPLE {
            return;
        }
        let fps = self.frames as f64 / self.seconds;
        self.status = format!(
            "{fps:.0} FPS   |   {:.2}x real time",
            (t - self.start).max(0.) / self.seconds
        );
        if !freeze {
            if self.history.len() == COLUMNS {
                self.history.pop_front();
            }
            self.history.push_back(self.worst_ms);
        }
        self.start = t;
        self.seconds = 0.;
        self.frames = 0;
        self.worst_ms = 0.;
    }
}

#[derive(Component)]
pub(super) enum Display {
    Stats,
    Pose,
    Worst,
}
#[derive(Component)]
pub(super) struct Column(usize);

pub(super) fn readouts(p: &mut ChildSpawnerCommands, s: &Picker) {
    if s.overlay.preferences.telemetry {
        p.spawn((label("", 14., TEXT), Display::Pose));
    }
    if s.overlay.preferences.stats {
        p.spawn((label("", 14., MUTED), Display::Stats));
    }
}

pub(super) fn timeline(root: &mut ChildSpawnerCommands, s: &Picker) {
    let (mut panel, bg, border) = card(396.);
    panel.position_type = PositionType::Absolute;
    panel.right = px(16);
    panel.bottom = px(16);
    root.spawn((panel, bg, border)).with_children(|p| {
        p.spawn(row()).with_children(|r| {
            r.spawn(Node {
                flex_grow: 3.,
                ..default()
            })
            .with_child(label(Id::Timeline.widget().label, 16., TEXT));
            button(r, "Close", Action::Hud(Id::Timeline), FIELD, TEXT, 30.);
        });
        p.spawn((label("", 14., MINT), Display::Stats));
        p.spawn((label("", 14., MUTED), Display::Worst));
        p.spawn((
            Node {
                height: px(70),
                width: percent(100),
                column_gap: px(2),
                align_items: AlignItems::FlexEnd,
                ..default()
            },
            BackgroundColor(FIELD),
        ))
        .with_children(|r| {
            for i in 0..COLUMNS {
                r.spawn((
                    Column(i),
                    Node {
                        flex_grow: 1.,
                        height: px(0),
                        ..default()
                    },
                    BackgroundColor(MINT),
                ));
            }
        });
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
    time: Res<Time<Real>>,
    s: Res<Picker>,
    runtime: Res<Runtime>,
    mut meter: ResMut<Meter>,
    mut displays: Query<(&Display, &mut Text)>,
    poses: Query<&Transform, With<Subject>>,
    mut bars: Query<(&Column, &mut Node, &mut BackgroundColor)>,
) {
    if s.screen != Screen::Running {
        if meter.frames != 0 || !meter.status.is_empty() {
            *meter = default();
        }
        return;
    }
    if meter.clear != s.overlay.clear {
        *meter = Meter {
            clear: s.overlay.clear,
            start: runtime.time,
            ..default()
        };
    }
    meter.sample(time.delta_secs_f64(), runtime.time, s.overlay.freeze);
    if meter.frames != 0 && !s.is_changed() {
        return;
    }
    let worst = meter.history.iter().copied().fold(0., f64::max);
    for (what, mut text) in &mut displays {
        let next = match what {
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
            Display::Worst => format!("Frame peak {worst:.1} ms / 16.7 ms   |   Last 10 s"),
        };
        if text.0 != next {
            text.0 = next;
        }
    }
    for (column, mut node, mut bg) in &mut bars {
        let index = column.0 + meter.history.len();
        let value = index
            .checked_sub(COLUMNS)
            .and_then(|i| meter.history.get(i))
            .copied()
            .unwrap_or(0.);
        node.height = percent((100. * value / worst.max(33.34)) as f32);
        bg.0 = if value > 1000. / 60. {
            Color::srgb_u8(250, 190, 90)
        } else {
            MINT
        };
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn timeline_uses_wall_time_and_keeps_frozen_frames() {
        let mut m = Meter::default();
        for i in 1..=100 {
            m.sample(0.125, i as f64 * 0.25, false);
        }
        assert_eq!(m.history.len(), 40);
        assert_eq!(m.status, "8 FPS   |   2.00x real time");
        m.sample(0.5, 25., true);
        assert_eq!(m.history.back(), Some(&125.));
        assert_eq!(m.status, "2 FPS   |   0.00x real time");
    }
}
