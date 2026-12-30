//! Bind live controls and telemetry to the current page of the controls drawer.
use super::{
    live::Runtime,
    ui::{self, MINT, MUTED, TEXT},
};
use bevy::prelude::*;
use rumoca_lab::{
    Panel, Shortcut,
    actions::LEGEND,
    instruments::{Adjustment, Gauge},
};

#[derive(Component)]
pub(super) enum Value {
    Control(usize, Adjustment),
    Reading(Gauge),
}

impl Value {
    fn text(&self, panel: &Panel, levels: &[f64], readings: &[f64]) -> String {
        match self {
            Self::Control(i, a) => {
                let Some(&value) = levels.get(*i) else {
                    return String::new();
                };
                let (pressed, notice) = panel.adjustment_state(a, value, readings);
                if let Some(notice) = notice {
                    return notice;
                }
                match a.gesture {
                    "count" => String::new(),
                    "toggle" => if pressed {
                        LEGEND.on_label
                    } else {
                        LEGEND.off_label
                    }
                    .into(),
                    "select" => a
                        .options
                        .get(value as usize)
                        .copied()
                        .unwrap_or(LEGEND.unavailable)
                        .into(),
                    _ => quantity(value, LEGEND.control_precision, a.unit),
                }
            }
            Self::Reading(g) => readings
                .get(g.index)
                .map_or_else(String::new, |n| g.text(*n)),
        }
    }
}

fn quantity(n: f64, precision: usize, unit: &str) -> String {
    if !n.is_finite() {
        return LEGEND.unavailable.into();
    }
    if unit.is_empty() || unit == "1" {
        return format!("{n:.precision$}");
    }
    format!("{n:.precision$} {unit}")
}

pub(super) fn sample(
    live: Res<Runtime>,
    mut fields: Query<(&Value, &mut Text)>,
    mut thumbs: Query<(&super::transmitter::Thumb, &mut Node)>,
) {
    if fields.is_empty() && thumbs.is_empty() {
        return;
    }
    let Some(panel) = live.controls() else {
        return;
    };
    let levels = panel.display_values();
    for (thumb, mut node) in &mut thumbs {
        thumb.paint(&mut node, &levels);
    }
    for (field, mut text) in &mut fields {
        let next = field.text(panel, &levels, &live.instruments);
        if text.0 != next {
            text.0 = next;
        }
    }
}

struct Row {
    bank: &'static str,
    label: String,
    value: Option<Value>,
    buttons: Vec<rumoca_lab::Chord>,
}

fn rows(panel: &Panel, section: &str) -> Vec<Row> {
    let instruments = panel.instruments();
    let mut controls: Vec<_> = instruments.adjustments.into_iter().enumerate().collect();
    let mut rows = Vec::new();
    for Shortcut {
        id,
        label,
        mut buttons,
    } in panel.shortcuts()
    {
        let value = controls
            .iter()
            .position(|(_, a)| a.id == id)
            .map(|pos| controls.remove(pos));
        if let Some((_, a)) = &value {
            for (button, end) in buttons.iter_mut().zip(a.ordered_endpoints()) {
                if !end.is_empty() {
                    button.label = format!("{end} {}", button.label);
                }
            }
        }
        rows.push(Row {
            bank: value.as_ref().map_or("", |(_, a)| a.bank),
            label,
            value: value.map(|(i, a)| Value::Control(i, a)),
            buttons,
        });
    }
    for gauge in instruments.gauges {
        let pos = rows
            .iter()
            .rposition(|r| r.bank == gauge.bank)
            .map_or(rows.len(), |i| i + 1);
        rows.insert(
            pos,
            Row {
                bank: gauge.bank,
                label: gauge.label.into(),
                value: Some(Value::Reading(gauge)),
                buttons: Vec::new(),
            },
        );
    }
    rows.retain(|r| panel.page(r.bank).map_or("controls", |p| p.section) == section);
    rows
}

type Line = Vec<Row>;

fn banks(rows: &[Row]) -> Vec<&'static str> {
    let mut names = Vec::new();
    for item in rows {
        if !item.bank.is_empty() && !names.contains(&item.bank) {
            names.push(item.bank);
        }
    }
    names
}

fn lines(rows: Vec<Row>, selected: Option<&str>) -> Vec<Line> {
    let mut gauges: Vec<Line> = Vec::new();
    let mut actions = Vec::new();
    for row in rows {
        if !row.bank.is_empty() && Some(row.bank) != selected {
            continue;
        }
        if matches!(row.value, Some(Value::Reading(_))) {
            if let Some(last) = gauges.last_mut().filter(|last| last.len() < 2) {
                last.push(row);
            } else {
                gauges.push(vec![row]);
            }
        } else {
            actions.push(vec![row]);
        }
    }
    gauges.extend(actions);
    gauges
}

fn tabs(body: &mut ChildSpawnerCommands, banks: &[&'static str], active: usize) {
    for chunk in banks.chunks(if banks.len() == 6 { 3 } else { 5 }) {
        let mut layout = ui::row();
        layout.column_gap = px(3);
        body.spawn(layout).with_children(|r| {
            for &name in chunk {
                let selected = name == banks[active];
                ui::button(
                    r,
                    name,
                    super::Action::ControlBank(name),
                    if selected { MINT } else { ui::FIELD },
                    if selected { ui::BASE } else { TEXT },
                    40.,
                );
            }
        });
    }
}

fn display_row(parent: &mut ChildSpawnerCommands, line: Line, controller: bool) {
    parent.spawn(ui::row()).with_children(|r| {
        for item in line {
            if let Some(Value::Reading(gauge)) = item.value {
                r.spawn(Node {
                    flex_grow: 1.,
                    flex_basis: px(0),
                    flex_direction: FlexDirection::Column,
                    ..default()
                })
                .with_children(|cell| {
                    cell.spawn(ui::label(item.label, 13., MUTED));
                    cell.spawn((ui::label("", 16., MINT), Value::Reading(gauge)));
                });
                continue;
            }
            r.spawn(Node {
                flex_grow: 1.,
                flex_basis: px(0),
                ..default()
            })
            .with_child(ui::label(item.label, 14., TEXT));
            if let Some(field) = item.value {
                r.spawn((ui::label("", 14., MINT), field));
            }
            for chord in &item.buttons {
                super::pad::key_button(r, chord, controller);
            }
        }
    });
}

pub(super) fn render(
    body: &mut ChildSpawnerCommands,
    panel: &Panel,
    display: &super::overlay::Display,
    size: usize,
    controller: bool,
) {
    let players = display.section == Some(rumoca_lab::actions::Id::Players);
    let rows = rows(panel, if players { "players" } else { "controls" });
    let names = banks(&rows);
    let index = names
        .iter()
        .position(|name| *name == display.bank)
        .unwrap_or(0);
    let selected = names.get(index).copied();
    let detail = selected
        .and_then(|s| panel.page(s))
        .filter(|p| !p.detail.is_empty());
    if let Some(page) = detail {
        body.spawn(ui::label(page.detail, 14., MUTED));
    }
    let size = size.saturating_sub(usize::from(detail.is_some())).max(1);
    let content = lines(rows, selected);
    let size = if names.len() > 1 {
        tabs(body, &names, index);
        // A row of paired gauges is shorter than a button row.
        let saved = usize::from(content.iter().filter(|row| row.len() > 1).count() >= 3);
        (size + saved)
            .saturating_sub(names.len().div_ceil(5))
            .max(1)
    } else {
        size
    };
    let pages = content.len().div_ceil(size).max(1);
    let page = display.page.min(pages - 1);
    for line in content.into_iter().skip(page * size).take(size) {
        display_row(body, line, controller);
    }
    super::pad::pagination(body, page, pages);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn race_bank_is_scoped_to_the_connected_inputs_and_pairs_the_eight_readings() {
        let mut boat = Panel::for_entity("Hobie16").unwrap();
        let mut names: Vec<_> = boat.inputs().into_iter().map(|(key, _)| key).collect();
        names.retain(|id| !matches!(id.as_str(), "startSignal" | "startSequence" | "fleetSize"));
        boat.connect(&names).unwrap();
        assert!(!banks(&rows(&boat, "controls")).contains(&"Regatta"));
        let mut boat = Panel::for_entity("Hobie16").unwrap();
        names.extend([
            "startSignal".to_owned(),
            "startSequence".to_owned(),
            "fleetSize".to_owned(),
        ]);
        boat.connect(&names).unwrap();
        let race = rows(&boat, "controls");
        assert!(banks(&race).contains(&"Regatta"));
        assert!(!banks(&race).contains(&"Fleet"));
        assert!(boat.has_page_in("players"));
        let fleet = lines(rows(&boat, "players"), Some("Fleet"));
        assert!(fleet.iter().flatten().any(|r| r.label == "NPC opponents"));
        assert!(fleet.iter().flatten().all(|r| r.label != "Call a start"));
        let pages = lines(race, Some("Regatta"));
        assert_eq!(pages.iter().filter(|row| row.len() == 2).count(), 4);
        assert!(pages.iter().flatten().any(|r| r.label == "Call a start"));
        assert!(pages.iter().flatten().all(|r| r.bank != "Helm"));
    }
}
