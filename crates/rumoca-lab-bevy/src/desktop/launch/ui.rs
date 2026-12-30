pub(super) mod icons;

use super::{Action, Catalog, Panel, Picker, Screen, lobby, menu::placement};
use bevy::{picking::hover::Hovered, prelude::*};
use rumoca_lab::actions::{LAYOUT, LEGEND, TIMELINE};

use super::skin::rgb;
use rumoca_lab::actions::PALETTES;

pub const BASE: Color = rgb(PALETTES[0].canvas);
pub(super) const CARD: Color = rgb(PALETTES[0].panel);
pub(super) const FIELD: Color = rgb(PALETTES[0].field);
pub(super) const EDGE: Color = rgb(PALETTES[0].line);
pub(super) const MINT: Color = rgb(PALETTES[0].accent);
pub(super) const TEXT: Color = rgb(PALETTES[0].text);
pub(super) const MUTED: Color = rgb(PALETTES[0].muted);
pub(super) const HIGHLIGHT: Color = rgb(PALETTES[0].highlight);
pub(super) const SELECT: Color = Color::srgb_u8(34, 83, 99);

#[derive(Component)]
pub struct Tint(pub(super) Color);

pub fn hover(mut buttons: Query<(&Hovered, &Tint, &mut BackgroundColor), Changed<Hovered>>) {
    for (i, base, mut color) in &mut buttons {
        color.0 = if !i.0 {
            base.0
        } else {
            base.0.mix(&Color::WHITE, 0.15)
        };
    }
}
pub(super) fn label(text: impl Into<String>, size: f32, color: Color) -> impl Bundle {
    (
        Text::new(text.into()),
        TextFont::from_font_size(size),
        TextColor(color),
    )
}
pub(super) fn row() -> Node {
    Node {
        width: percent(100),
        column_gap: px(12),
        align_items: AlignItems::Center,
        ..default()
    }
}
pub(super) fn clickable<'a>(
    parent: &'a mut ChildSpawnerCommands,
    action: Action,
    bg: Color,
    node: Node,
) -> EntityCommands<'a> {
    let mut entity = parent.spawn((Hovered::default(), Tint(bg), BackgroundColor(bg), node));
    entity.observe(
        move |ev: On<PointerClick>, mut state: ResMut<Picker>, catalog: Res<Catalog>| {
            if ev.button == PointerButton::Primary {
                state.apply(action, &catalog);
            }
        },
    );
    entity
}

pub(super) fn button(
    parent: &mut ChildSpawnerCommands,
    name: &str,
    action: Action,
    bg: Color,
    fg: Color,
    height: f32,
) {
    clickable(
        parent,
        action,
        bg,
        Node {
            height: px(height),
            flex_grow: 1.,
            flex_basis: px(0),
            justify_content: JustifyContent::Center,
            align_items: AlignItems::Center,
            border: UiRect::all(px(1)),
            border_radius: BorderRadius::all(px(8)),
            ..default()
        },
    )
    .insert(BorderColor::all(if bg == MINT || bg == SELECT {
        MINT
    } else {
        EDGE
    }))
    .with_child(label(name, if height > 39. { 16. } else { 14. }, fg));
}
pub(super) fn full(
    p: &mut ChildSpawnerCommands,
    name: &str,
    a: Action,
    bg: Color,
    fg: Color,
    h: f32,
) {
    p.spawn(row())
        .with_children(|r| button(r, name, a, bg, fg, h));
}
pub(super) fn selector(row: &mut ChildSpawnerCommands, title: &str, value: &str, screen: Screen) {
    row.spawn(Node {
        flex_grow: 1.,
        flex_basis: px(0),
        flex_direction: FlexDirection::Column,
        row_gap: px(7),
        ..default()
    })
    .with_children(|field| {
        field.spawn(label(title, 15., TEXT));
        full(
            field,
            &format!("{value}    >"),
            Action::Open(screen),
            FIELD,
            TEXT,
            44.,
        );
    });
}
fn list(p: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog) {
    let world = &c.worlds[s.world];
    let point = &world.spawn_points[s.point];
    if s.screen == Screen::Entities {
        p.spawn(label(
            format!("{}   |   {}", placement::ENTITY, point.label),
            24.,
            TEXT,
        ));
        let (best, rest): (Vec<_>, Vec<_>) = c
            .entities
            .iter()
            .enumerate()
            .partition(|(_, item)| point.suggest.iter().any(|rule| rule.matches(&item.tags)));
        for (title, items, fg) in [
            (placement::SUGGESTED, best, MINT),
            (
                if point.suggest.is_empty() {
                    placement::ALLENTITIES
                } else {
                    placement::OTHERENTITIES
                },
                rest,
                MUTED,
            ),
        ] {
            if items.is_empty() {
                continue;
            }
            p.spawn(label(title, 16., fg));
            for group in items.chunks(3) {
                p.spawn(row()).with_children(|r| {
                    for &(index, item) in group {
                        button(
                            r,
                            &item.name,
                            Action::Entity(index),
                            if s.entity == index { SELECT } else { FIELD },
                            fg,
                            35.,
                        );
                    }
                });
            }
        }
    } else {
        let points = s.screen == Screen::Spawns;
        p.spawn(label(
            if points {
                placement::SPAWN
            } else {
                placement::WORLD
            },
            26.,
            TEXT,
        ));
        let count = if points {
            world.spawn_points.len()
        } else {
            c.worlds.len()
        };
        for first in (0..count).step_by(2) {
            p.spawn(row()).with_children(|r| {
                for i in first..(first + 2).min(count) {
                    let (name, a, chosen) = if points {
                        (&world.spawn_points[i].label, Action::Point(i), i == s.point)
                    } else {
                        (&c.worlds[i].name, Action::World(i), i == s.world)
                    };
                    button(
                        r,
                        name,
                        a,
                        if chosen { SELECT } else { FIELD },
                        if chosen { MINT } else { TEXT },
                        44.,
                    );
                }
            });
        }
    }
    full(p, "Back", Action::Back, BASE, TEXT, 38.);
}
fn editor(p: &mut ChildSpawnerCommands, s: &Picker) {
    use super::menu::wardrobe as w;

    p.spawn(label(w::TITLE, 26., TEXT));
    for (field, name, a) in [
        (w::OUTFIT, w::SHIRT_LABELS[s.shirt], Action::Shirt),
        (w::COLOR, w::COLOR_LABELS[s.color], Action::Color),
        (w::HAIR, w::HAIR_LABELS[s.hair], Action::Hair),
        (w::SKIN, w::SKIN_LABELS[s.skin], Action::Skin),
    ] {
        p.spawn(label(field, 14., MUTED));
        full(p, &format!("{name}   >"), a, FIELD, TEXT, 39.);
    }
    full(p, w::SPAWN, Action::Start, MINT, BASE, 44.);
    full(p, w::BACK, Action::Back, BASE, TEXT, 36.);
}
#[derive(Component)]
pub struct Status;

fn launch_card(root: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog) {
    let world = &c.worlds[s.world];
    let location = [
        c.entities[s.entity].name.as_str(),
        world.name.as_str(),
        world.spawn_points[s.point].label.as_str(),
    ]
    .join(LEGEND.location_separator);
    root.spawn((
        BackgroundColor(BASE),
        Node {
            position_type: PositionType::Absolute,
            left: px(0),
            top: px(0),
            width: percent(100),
            height: percent(100),
            justify_content: JustifyContent::Center,
            align_items: AlignItems::Center,
            ..default()
        },
    ))
    .with_children(|backdrop| {
        backdrop
            .spawn((
                BackgroundColor(CARD),
                BorderColor::all(EDGE),
                Node {
                    width: px(LAYOUT.heading_width),
                    max_width: percent(100),
                    flex_direction: FlexDirection::Column,
                    row_gap: px(LAYOUT.heading_gap),
                    padding: UiRect::all(px(LAYOUT.panel_inset)),
                    border: UiRect::all(px(1)),
                    border_radius: BorderRadius::all(px(LAYOUT.panel_inset)),
                    ..default()
                },
            ))
            .with_children(|card| {
                card.spawn((
                    label(
                        rumoca_lab::actions::LOADING,
                        LAYOUT.heading_title_size,
                        TEXT,
                    ),
                    Status,
                ));
                card.spawn(label(location, LAYOUT.heading_text_size, MUTED));
            });
    });
}
pub(super) fn telemetry(p: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog) {
    let item = &c.entities[s.entity];
    let size = LAYOUT.heading_text_size;
    p.spawn(label(&item.name, LAYOUT.heading_title_size, TEXT));
    let world = &c.worlds[s.world];
    let location = [
        world.name.as_str(),
        world.spawn_points[s.point].label.as_str(),
    ]
    .join(LEGEND.location_separator);
    p.spawn(label(location, size, MUTED));
    if let Some(status) = s.optimized_summary() {
        p.spawn(label(status, size, MUTED));
        if s.hardware.warning() {
            let h = &super::menu::HARDWARE;
            p.spawn(label(h.warning_label, size, HIGHLIGHT));
            full(
                p,
                h.recalibrate,
                Action::Hardware(super::hardware::Command::Recalibrate),
                FIELD,
                MINT,
                44.,
            );
        }
    }
    let rig = item.rig.is_some();
    let status;
    let hint = if item.files.is_empty() && item.id != "none" && !rig {
        "3D asset unavailable"
    } else if rig {
        rumoca_lab::actions::LOADING_RIG
    } else if item.id == "none" {
        "WASD move"
    } else {
        use super::binding::Binding;
        match c.worlds[s.world].bindings.get(&item.id) {
            Some(Binding::Missing(services)) => {
                status = format!(
                    "{}   |   {} {}",
                    placement::PREVIEW,
                    placement::MISSING,
                    services.join(", ")
                );
                &status
            }
            Some(_) => rumoca_lab::actions::LOADING,
            None => {
                status = format!("{}   |   {}", placement::PREVIEW, placement::DISCONNECTED);
                &status
            }
        }
    };
    p.spawn((label(hint, size, MINT), Status));
    if s.fleet.is_some() {
        p.spawn((label("Connecting to relays", size, MINT), lobby::Connection));
    }
    p.spawn((label("", size, TEXT), super::instruments::Display::Pose));
}
#[derive(Clone, Copy, PartialEq)]
pub(super) struct Viewport {
    pub size: Vec2,
    pub rows: usize,
    pub stacked: bool,
}

impl Viewport {
    pub fn fit(window: Vec2, map: bool, timeline: bool) -> (Self, f32) {
        let gap = LAYOUT.margin;
        let body = if timeline {
            Vec2::new(TIMELINE.width as f32, LAYOUT.min_timeline_height)
        } else if map {
            Vec2::new(LAYOUT.dock_width, LAYOUT.min_map_height)
        } else {
            Vec2::new(LAYOUT.dock_width, 320.)
        };
        let minimum = body + Vec2::new(gap * 2., LAYOUT.dock_height + 3. * gap);
        let scale = (window / minimum).min_element().clamp(0.5, 1.);
        let size = window / scale;
        let stacked = size.x < LAYOUT.dock_width + body.x + gap * 3.;
        let rows = ((size.y - 236.) / 48.).clamp(2., 9.) as usize;
        (
            Self {
                size,
                stacked,
                rows,
            },
            scale,
        )
    }
}

pub fn refresh(
    mut commands: Commands,
    s: Res<Picker>,
    c: Res<Catalog>,
    browser: Res<lobby::Browser>,
    server: Res<AssetServer>,
    mut icons: Local<icons::TabIcons>,
    mut images: ResMut<Assets<Image>>,
    runtime: Res<super::live::Runtime>,
    mut previous: Local<Option<(bool, bool, bool, Viewport)>>,
    mut scale: ResMut<UiScale>,
    windows: Query<&Window>,
    old: Query<Entity, With<Panel>>,
) {
    let ready = runtime.controls().is_some();
    let window = windows
        .iter()
        .next()
        .map_or(Vec2::new(1180., 760.), |w| Vec2::new(w.width(), w.height()));
    let factor = s
        .overlay
        .preferences
        .value(rumoca_lab::actions::Id::Scale)
        .parse::<f32>()
        .unwrap_or(100.)
        / 100.;
    let window = window / factor;
    let (viewport, ratio) = Viewport::fit(window, s.overlay.map, s.overlay.timeline);
    let ratio = if s.screen == Screen::Running {
        ratio
    } else {
        let height = match s.screen {
            Screen::Menu => {
                700. + if s.hardware.optimized { 80. } else { 0. }
                    + if s.contest(&c).is_some() { 60. } else { 0. }
                    + if s.advanced { 32. } else { 0. }
            }
            Screen::Hardware | Screen::Tuning => 736.,
            _ => 540.,
        };
        (window.x / 660.).min(window.y / height).clamp(0.5, 1.)
    };
    let ratio = factor * ratio;
    if scale.0 != ratio {
        scale.0 = ratio;
    }
    let sticks = runtime
        .controls()
        .and_then(rumoca_lab::Panel::active_transmitter)
        .is_some();
    let loading = runtime.loading() && s.formation.is_none() && !s.tuning.active();
    let layout = Some((ready, sticks, loading, viewport));
    if !s.is_changed()
        && *previous == layout
        && !(s.screen == Screen::Rooms && browser.is_changed())
    {
        return;
    }
    *previous = layout;
    for id in &old {
        commands.entity(id).despawn();
    }
    let run = s.screen == Screen::Running;
    let editor_open = s.screen == Screen::Editor;
    let list_open = matches!(s.screen, Screen::Worlds | Screen::Entities | Screen::Spawns);
    commands
        .spawn((
            Panel,
            Node {
                width: percent(100),
                height: percent(100),
                padding: UiRect::all(px(16)),
                align_items: if run {
                    AlignItems::FlexStart
                } else {
                    AlignItems::Center
                },
                justify_content: if run || editor_open {
                    JustifyContent::FlexStart
                } else {
                    JustifyContent::Center
                },
                ..default()
            },
        ))
        .with_children(|root| {
            if run && loading {
                launch_card(root, &s, &c);
                return;
            }
            if run {
                super::overlay::render(
                    root,
                    &s,
                    &c,
                    &runtime,
                    viewport,
                    &server,
                    (&mut icons, &mut images),
                );
                s.trial_overlay(root, &c);
                return;
            }
            root.spawn((
                Node {
                    width: px(if editor_open {
                        346
                    } else if list_open {
                        770
                    } else {
                        640
                    }),
                    max_width: percent(100),
                    flex_direction: FlexDirection::Column,
                    padding: UiRect::all(px(if run {
                        16
                    } else if list_open {
                        24
                    } else {
                        35
                    })),
                    row_gap: px(
                        if run || list_open || matches!(s.screen, Screen::Menu | Screen::Tuning) {
                            9
                        } else {
                            14
                        },
                    ),
                    border: UiRect::all(px(1)),
                    border_radius: BorderRadius::all(px(if run { 9 } else { 20 })),
                    ..default()
                },
                BackgroundColor(CARD),
                BorderColor::all(EDGE),
            ))
            .with_children(|p| match s.screen {
                Screen::Rooms => lobby::list(p, &s, &c, &browser),
                Screen::Menu => {
                    let mark = icons.mark(&mut images, super::skin::palette(&s));
                    super::menu::render(p, &s, &c, mark);
                }
                Screen::Hardware => s.hardware.render(p),
                Screen::Tuning => s.scene_settings(p, &c),
                Screen::Preparing => s.testing(p, &c),
                Screen::Running => unreachable!(),
                Screen::Editor => editor(p, &s),
                _ => list(p, &s, &c),
            });
        });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn narrow_viewports_reserve_space_for_the_dock() {
        for window in [
            Vec2::new(600., 386.),
            Vec2::new(390., 715.),
            Vec2::new(844., 390.),
        ] {
            let (view, ratio) = Viewport::fit(window, true, false);
            assert!(
                view.size.y + 0.1
                    >= LAYOUT.min_map_height + LAYOUT.dock_height + 3. * LAYOUT.margin
            );
            assert!(view.size.x + 0.1 >= LAYOUT.dock_width + 2. * LAYOUT.margin);
            assert!(ratio <= 1.);
        }
        assert!(Viewport::fit(Vec2::new(600., 386.), true, false).0.stacked);
        assert!(!Viewport::fit(Vec2::new(1180., 760.), true, false).0.stacked);
    }
}
