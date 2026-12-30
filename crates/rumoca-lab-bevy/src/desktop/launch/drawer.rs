use super::{
    Action, Catalog, Picker, pad,
    ui::{FIELD, MINT, MUTED, SELECT, TEXT, button, full, label, row},
};
use bevy::prelude::*;
use rumoca_lab::Panel;
use rumoca_lab::actions::{Id, LAYOUT, LEGEND};

pub(super) fn toolbar(
    root: &mut ChildSpawnerCommands,
    s: &Picker,
    c: &Catalog,
    panel: Option<&Panel>,
) {
    if s.active(Id::Stats) {
        super::instruments::fps(root);
    }
    let telemetry = s.active(Id::Telemetry) && s.supports(c, Id::Telemetry, panel);
    let pins = Id::shortcuts()
        .filter_map(|id| {
            let on = s.active(id);
            let label = s
                .overlay
                .preferences
                .shortcut(id, on, s.supports(c, id, panel))?;
            Some((id, on, label))
        })
        .collect::<Vec<_>>();
    if !telemetry && pins.is_empty() {
        return;
    }
    let (mut heading, bg, border) = super::overlay::card(LAYOUT.heading_width);
    heading.row_gap = px(LAYOUT.heading_gap);
    root.spawn((heading, bg, border)).with_children(|p| {
        if telemetry {
            super::ui::telemetry(p, s, c);
        }
        shortcuts(p, &pins);
    });
}

fn shortcuts(p: &mut ChildSpawnerCommands, pins: &[(Id, bool, &str)]) {
    for chunk in pins.chunks(4) {
        let mut line = row();
        line.column_gap = px(5);
        p.spawn(line).with_children(|r| {
            for &(id, on, title) in chunk {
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
        .with_child(label(id.widget().label, 16., MINT));
        if id.parent().is_some() {
            button(
                r,
                Id::Back.widget().label,
                Action::Hud(Id::Back),
                FIELD,
                TEXT,
                32.,
            );
        }
        button(
            r,
            Id::Close.widget().label,
            Action::Hud(Id::Close),
            FIELD,
            TEXT,
            32.,
        );
    });
}

fn hints(p: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog, controls: Option<&Panel>) {
    let item = &c.entities[s.entity];
    p.spawn(label(LEGEND.orbit_hint, 14., MUTED));
    if item.id == "none" {
        p.spawn(label(LEGEND.move_hint, 14., TEXT));
    } else if item.rig.is_some() {
        p.spawn(label(LEGEND.walk_hint, 14., TEXT));
    } else if item.panel.is_some() && controls.is_none() {
        p.spawn(label(LEGEND.wait_hint, 14., MUTED));
    }
}

fn fidelity(p: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog) {
    let widget = Id::Fidelity.widget();
    let title = s
        .selected_fidelity(c)
        .map(|f| f.label().label)
        .unwrap_or_else(|| widget.choices[0].label.into());
    let launch = &c.worlds[s.world].spawn_points[s.point].label;
    button(
        p,
        &format!("{}   {title}", widget.label),
        Action::Hud(Id::Fidelity),
        FIELD,
        TEXT,
        36.,
    );
    p.spawn(label(
        LEGEND.restart_hint.replace("{launch}", launch),
        13.,
        MUTED,
    ));
    if let Some(selected) = s.selected_fidelity(c) {
        let detail = selected.label().detail;
        if !detail.is_empty() {
            p.spawn(label(detail, 13., MUTED));
        }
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
        Id::Controls | Id::Players => {
            if section == Id::Controls {
                hints(p, s, c, controls);
            }
            if let Some(panel) = controls {
                if section == Id::Controls && s.controller {
                    p.spawn(label(LEGEND.controller_hint, 13., MINT));
                }
                super::dashboard::render(
                    p,
                    panel,
                    &s.overlay,
                    size.saturating_sub(2).max(1),
                    s.controller,
                );
            }
        }
        Id::Keyboard => {
            for id in Id::keyboard() {
                if s.supports(c, id, controls) {
                    let mut caption = id.caption(s.active(id));
                    let pad = id.widget().gamepad_hint;
                    let assigned = id != Id::Pause
                        || controls.is_none_or(|panel| panel.button_bindings().contains(&"pause"));
                    if s.controller && assigned && !pad.is_empty() {
                        caption.push_str(" · ");
                        caption.push_str(pad);
                    }
                    p.spawn(label(caption, 15., TEXT));
                }
            }
        }
        Id::Explorer => {
            for item in [&c.worlds[s.world], &c.entities[s.entity]] {
                p.spawn(label(item.name.clone(), 16., MINT));
                p.spawn(label(item.model.clone(), 13., TEXT));
                if !item.tags.is_empty() {
                    p.spawn(label(item.tags.join(" · "), 13., MUTED));
                }
                for credit in &item.credits {
                    p.spawn(label(credit.text.clone(), 13., MUTED));
                }
            }
        }
        Id::Diagnostics => {
            let mut rows: Vec<Vec<Id>> = Vec::new();
            let paired =
                |id: Id| id != Id::Physics && id.widget().role == rumoca_lab::actions::Role::Toggle;
            for id in section
                .children()
                .into_iter()
                .filter(|&id| s.supports(c, id, controls))
            {
                if paired(id)
                    && let Some(pair) = rows.last_mut()
                    && pair.len() == 1
                    && paired(pair[0])
                {
                    pair.push(id);
                } else {
                    rows.push(vec![id]);
                }
            }
            let capacity = if rows.len() <= size + 2 {
                size + 2
            } else {
                size.max(1)
            };
            let pages = rows.len().div_ceil(capacity).max(1);
            let page = s.overlay.page.min(pages - 1);
            for keys in rows.iter().skip(page * capacity).take(capacity) {
                p.spawn(row()).with_children(|r| {
                    for &id in keys {
                        s.row_command(r, id, controls, c);
                    }
                });
            }
            pad::pagination(p, page, pages);
            return;
        }
        Id::InspectPart => {
            if let Some(panel) = controls {
                super::inspection::part_menu(p, &s.overlay, panel, size);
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
        if !s.supports(c, id, controls) {
            continue;
        }
        if id == Id::Fidelity {
            fidelity(p, s, c);
        } else {
            s.command(p, id, c);
        }
    }
    if section == Id::Radio
        && let Some(station) = &s.overlay.station
    {
        let t = station.player.current();
        p.spawn(label(format!("{}  ·  {}", t.artist, t.license), 13., MUTED));
        if station.failed {
            p.spawn(label(
                "Playback failed. Select a track and press Play to retry.",
                13.,
                MUTED,
            ));
        }
    }
    if section == Id::Audio {
        for credit in &c.entities[s.entity].credits {
            p.spawn(label(credit.text.clone(), 13., MUTED));
        }
    }
}
