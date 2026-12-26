use super::{
    Action, Catalog, Picker, pad,
    ui::{FIELD, MINT, MUTED, SELECT, TEXT, button, full, label, row},
};
use bevy::prelude::*;
use rumsim_bevy::hud::Id;
use rumsim_session::Panel;

pub(super) fn shortcuts(
    p: &mut ChildSpawnerCommands,
    s: &Picker,
    c: &Catalog,
    panel: Option<&Panel>,
) {
    let pins = Id::shortcuts()
        .filter(|&id| s.overlay.preferences.pinned(id) && s.supports(c, id, panel))
        .collect::<Vec<_>>();
    for chunk in pins.chunks(4) {
        let mut line = row();
        line.column_gap = px(5);
        p.spawn(line).with_children(|r| {
            for &id in chunk {
                let on = s.active(id);
                let widget = id.widget();
                let title = if on && !widget.active_label.is_empty() {
                    &widget.active_label
                } else {
                    &widget.shortcut
                };
                button(
                    r,
                    title,
                    Action::Hud(id),
                    if on { SELECT } else { FIELD },
                    if on { MINT } else { TEXT },
                    32.,
                );
            }
        });
    }
}

fn header(p: &mut ChildSpawnerCommands, id: Id) {
    p.spawn(row()).with_children(|r| {
        r.spawn(Node {
            flex_grow: 2.5,
            flex_basis: px(0),
            ..default()
        })
        .with_child(label(&id.widget().label, 16., MINT));
        if id.parent().is_some() {
            button(
                r,
                &Id::Back.widget().label,
                Action::Hud(Id::Back),
                FIELD,
                TEXT,
                32.,
            );
        }
        button(
            r,
            &Id::Close.widget().label,
            Action::Hud(Id::Close),
            FIELD,
            TEXT,
            32.,
        );
    });
}

fn hints(p: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog, controls: Option<&Panel>) {
    let item = &c.entities[s.entity];
    p.spawn(label("Drag to orbit   /   Scroll to zoom", 14., MUTED));
    if item.id == "none" {
        p.spawn(label("W A S D   Move    Q E   Down / up", 14., TEXT));
    } else if item.rig.is_some() {
        p.spawn(label(
            "W A S D   Walk    R   Reset    V   Camera",
            14.,
            TEXT,
        ));
    } else if item.panel.is_some() && controls.is_none() {
        p.spawn(label("Waiting for the first simulation frame", 14., MUTED));
    }
}

pub(super) fn render(
    p: &mut ChildSpawnerCommands,
    s: &Picker,
    c: &Catalog,
    controls: Option<&Panel>,
    size: usize,
    section: Id,
) {
    header(p, section);
    match section {
        Id::Controls => {
            hints(p, s, c, controls);
            if let Some(panel) = controls {
                pad::rows(p, panel, s.overlay.page, size.saturating_sub(3).max(1));
            }
        }
        Id::Keyboard => {
            for id in [
                Id::Controls,
                Id::Pause,
                Id::CycleCamera,
                Id::Renderer,
                Id::Respawn,
                Id::MainMenu,
            ] {
                if s.supports(c, id, controls) {
                    p.spawn(label(id.caption(s.active(id)), 15., TEXT));
                }
            }
        }
        Id::Spawn => {
            let points = &c.worlds[s.world].spawn_points;
            let pages = points.len().div_ceil(size).max(1);
            let page = s.overlay.page.min(pages - 1);
            for (i, point) in points.iter().enumerate().skip(page * size).take(size) {
                let bg = if s.point == i { SELECT } else { FIELD };
                full(p, &point.label, Action::Relocate(i), bg, TEXT, 36.);
            }
            pad::pagination(p, page, pages);
        }
        Id::Shortcuts => {
            let mut line = row();
            line.column_gap = px(6);
            let pins = Id::shortcuts()
                .filter(|&id| s.supports(c, id, controls))
                .collect::<Vec<_>>();
            for chunk in pins.chunks(2) {
                p.spawn(line.clone()).with_children(|r| {
                    for &id in chunk {
                        let on = s.overlay.preferences.pinned(id);
                        let title = format!(
                            "{}  {}",
                            if on { "[x]" } else { "[ ]" },
                            id.widget().shortcut
                        );
                        button(
                            r,
                            &title,
                            Action::Pin(id),
                            if on { SELECT } else { FIELD },
                            if on { MINT } else { TEXT },
                            36.,
                        );
                    }
                });
            }
        }
        _ => {}
    }
    for id in section.children() {
        if s.supports(c, id, controls) {
            s.command(p, id);
        }
    }
}
