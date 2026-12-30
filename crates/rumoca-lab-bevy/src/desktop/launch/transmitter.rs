//! Two independent pointer captures for the entity's active transmitter.
use super::{
    live::Runtime,
    pad::Pad,
    ui::{MINT, TEXT, Viewport, label},
};
use bevy::{
    picking::{
        hover::Hovered,
        pointer::{PointerId, PointerLocation, PointerPressState},
    },
    prelude::*,
    ui::{UiGlobalTransform, Val2},
    window::PrimaryWindow,
};
use rumoca_lab::{
    Panel,
    actions::{LAYOUT, transmitter_stick},
    instruments::Adjustment,
};

#[derive(Clone, Copy, Component)]
pub(super) struct Thumb {
    axes: [&'static str; 2],
    slots: [usize; 2],
    neutral: [f64; 2],
    positive_left: bool,
}

impl Thumb {
    fn new(controls: &[Adjustment], axes: [&'static str; 2]) -> Option<Self> {
        let [x, y] = axes.map(|id| controls.iter().position(|a| a.id == id));
        let slots = [x?, y?];
        Some(Self {
            axes,
            slots,
            neutral: slots.map(|i| controls[i].neutral),
            positive_left: controls[slots[0]].positive_left,
        })
    }

    fn command(self, offset: Vec2, size: Vec2) -> [f64; 2] {
        let origin = -size * 0.5;
        let [x, y, ..] = transmitter_stick(
            offset.to_array().map(f64::from),
            [origin.x, origin.y, size.x, size.y].map(f64::from),
            self.positive_left,
            self.neutral,
        );
        [x, y]
    }

    fn apply(self, panel: &mut Panel, levels: [f64; 2]) {
        for (id, value) in self.axes.into_iter().zip(levels) {
            if let Err(message) = panel.set_level(id, value) {
                warn!("{message}");
            }
        }
    }

    pub(super) fn paint(self, node: &mut Node, levels: &[f64]) {
        let current = self.slots.map(|i| levels[i]);
        let [_, _, left, top] =
            transmitter_stick([0.; 2], [0., 0., 1., 1.], self.positive_left, current);
        node.left = percent(left as f32);
        node.top = percent(top as f32);
    }
}

#[derive(Clone, Copy)]
pub(super) struct Capture {
    pointer: PointerId,
    face: Entity,
    thumb: Thumb,
}

pub(super) fn sample(
    mut live: ResMut<Runtime>,
    mut pad: ResMut<Pad>,
    windows: Query<&Window, With<PrimaryWindow>>,
    pointers: Query<(&PointerId, &PointerPressState, &PointerLocation)>,
    faces: Query<(&ComputedNode, &UiGlobalTransform)>,
) {
    if pad.sticks.iter().all(Option::is_none) {
        return;
    }
    let Some(panel) = live.controls_mut() else {
        pad.sticks = [None; 2];
        return;
    };
    let read = |capture: Capture| {
        let window = windows.single().ok().filter(|w| w.focused)?;
        let (_, _, pointer) = pointers
            .iter()
            .find(|(id, buttons, _)| **id == capture.pointer && buttons.is_primary_pressed())?;
        let (node, transform) = faces.get(capture.face).ok()?;
        let point = pointer.location()?.position * window.scale_factor();
        let offset = transform.try_inverse()?.transform_point2(point);
        Some(capture.thumb.command(offset, node.size()))
    };
    for owner in &mut pad.sticks {
        let Some(capture) = *owner else { continue };
        let command = read(capture);
        capture
            .thumb
            .apply(panel, command.unwrap_or(capture.thumb.neutral));
        if command.is_none() {
            *owner = None;
        }
    }
}

pub(super) fn mount(parent: &mut ChildSpawnerCommands, panel: &Panel, view: Viewport) {
    let Some(layout) = panel.active_transmitter() else {
        return;
    };
    let controls = panel.instruments().adjustments;
    let size = (0.24 * view.size.x)
        .min(0.32 * view.size.y)
        .clamp(96., 168.);
    for (side, label) in layout.labels.into_iter().enumerate() {
        let Some(thumb) = Thumb::new(
            &controls,
            [layout.axes[2 * side], layout.axes[2 * side + 1]],
        ) else {
            continue;
        };
        let mut node = Node {
            width: px(size),
            height: px(size),
            position_type: PositionType::Absolute,
            bottom: px(LAYOUT.dock_height + 2. * LAYOUT.margin),
            border: UiRect::all(px(1)),
            border_radius: BorderRadius::MAX,
            justify_content: JustifyContent::Center,
            align_items: AlignItems::Center,
            ..default()
        };
        if side == 0 {
            node.left = percent(4);
        } else {
            node.right = percent(4);
        }
        parent
            .spawn((
                node,
                Hovered::default(),
                BackgroundColor(Color::srgba_u8(14, 43, 56, 119)),
                BorderColor::all(TEXT.with_alpha(0.66)),
            ))
            .observe(move |event: On<PointerPress>, mut pad: ResMut<Pad>| {
                if event.button == PointerButton::Primary && pad.sticks[side].is_none() {
                    pad.sticks[side] = Some(Capture {
                        pointer: event.pointer.id,
                        face: event.entity,
                        thumb,
                    });
                }
            })
            .with_children(|face| draw(face, thumb, label));
    }
}

fn draw(face: &mut ChildSpawnerCommands, thumb: Thumb, caption: &str) {
    face.spawn((
        label(caption.to_string(), 13., TEXT),
        Node {
            position_type: PositionType::Absolute,
            bottom: percent(103),
            ..default()
        },
        TextLayout::default().with_no_wrap(),
        Pickable::IGNORE,
    ));
    for (width, height) in [(px(1), percent(100)), (percent(100), px(1))] {
        face.spawn((
            Node {
                width,
                height,
                position_type: PositionType::Absolute,
                ..default()
            },
            BackgroundColor(TEXT.with_alpha(0.38)),
            Pickable::IGNORE,
        ));
    }
    face.spawn((
        thumb,
        Node {
            position_type: PositionType::Absolute,
            width: percent(20),
            height: percent(20),
            left: percent(50),
            top: percent(50),
            border_radius: BorderRadius::MAX,
            ..default()
        },
        UiTransform::from_translation(Val2::percent(-50., -50.)),
        BackgroundColor(MINT),
        Pickable::IGNORE,
    ));
}

#[cfg(test)]
mod tests {
    use super::*;
    struct Idle;
    impl rumoca_lab::Buttons for Idle {
        fn held(&self, _: &str) -> bool {
            false
        }
        fn tapped(&self, _: &str) -> bool {
            false
        }
    }

    #[test]
    fn mounts_both_controls_only_for_the_declared_detent() {
        let mut panel = Panel::for_entity("Rdd2").unwrap();
        let layout = panel.transmitter().unwrap();
        let visible = |panel: &Panel| {
            let mut world = World::new();
            let view = Viewport {
                size: Vec2::new(1024., 768.),
                stacked: false,
                rows: 9,
            };
            world
                .commands()
                .spawn_empty()
                .with_children(|root| mount(root, panel, view));
            world.flush();
            world.query::<&Thumb>().iter(&world).count()
        };
        assert_eq!(visible(&panel), 0);
        panel
            .set_level(layout.selector, layout.detent as f64)
            .unwrap();
        assert_eq!(visible(&panel), 2);
    }

    #[test]
    fn independent_sticks_follow_the_declared_mode_and_release_one_at_a_time() {
        let mut panel = Panel::for_entity("Rdd2").unwrap();
        assert!(panel.active_transmitter().is_none());
        let layout = panel.transmitter().unwrap();
        panel
            .set_level(layout.selector, layout.detent as f64)
            .unwrap();
        let [x, y, a, b] = panel.active_transmitter().unwrap().axes;
        let controls = panel.instruments().adjustments;
        let left = Thumb::new(&controls, [x, y]).unwrap();
        let right = Thumb::new(&controls, [a, b]).unwrap();
        let gate = Vec2::splat(160.);
        let demand = left.command(Vec2::splat(-200.), gate);
        assert!((demand[0] - std::f64::consts::FRAC_1_SQRT_2).abs() < 1e-8);
        left.apply(&mut panel, demand);
        right.apply(&mut panel, right.command(Vec2::new(40., -20.), gate));
        panel.update(&Idle, 0.02);
        let disarmed = panel.display_values();
        assert_eq!(left.slots.map(|i| disarmed[i]), left.neutral);
        assert_eq!(right.slots.map(|i| disarmed[i]), right.neutral);
        panel.set_switch("arm", true).unwrap();
        panel.update(&Idle, 0.02);
        let levels = panel.display_values();
        assert_eq!(left.slots.map(|i| levels[i]), demand);
        assert_eq!(right.slots.map(|i| levels[i]), [0.5, 0.25]);
        let mut node = Node::default();
        right.paint(&mut node, &levels);
        assert_eq!((node.left, node.top), (percent(70), percent(40)));
        left.apply(&mut panel, left.neutral);
        panel.update(&Idle, 0.02);
        let levels = panel.display_values();
        assert_eq!(left.slots.map(|i| levels[i]), left.neutral);
        assert_eq!(right.slots.map(|i| levels[i]), [0.5, 0.25]);
    }
}
