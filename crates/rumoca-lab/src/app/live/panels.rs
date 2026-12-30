//! Render the session commands and the chart using the same display settings as startup.
use super::{DIALOG, Display, Id, Session, widgets::Skin};
use crate::{
    actions::LAYOUT,
    chart::{STYLE, View},
};
use egui::{Rect, ScrollArea, Ui, vec2};
use std::time::Duration;

impl Session {
    pub fn display_changed(&mut self) {
        self.chart.release();
        self.meter.restart();
    }

    pub(super) fn toggle(&mut self, id: Id) {
        self.blur();
        self.panel = if self.panel == Some(id) {
            None
        } else {
            Some(id)
        };
    }

    pub fn show(&mut self, ui: &mut Ui, display: &mut Display, device: &str) {
        self.update();
        let rect = ui.max_rect();
        let settings = display.current();
        let theme = settings.colors();
        let compact = rect.width() < DIALOG.compact_width;
        let skin = Skin::new(theme, settings.factor(), compact);
        if display.draft.is_some() {
            ui.painter().rect_filled(rect, 0., theme.canvas);
            display.show(ui);
            return;
        }
        let area = rect.shrink(if compact {
            DIALOG.compact_gap
        } else {
            LAYOUT.margin
        });
        let bar_size = vec2(
            area.width().min(LAYOUT.dock_width),
            skin.row + 2. * LAYOUT.panel_inset,
        );
        let dock = Rect::from_min_size(area.left_bottom() - vec2(0., bar_size.y), bar_size);
        let mut map_area = area;
        if rect.width() > 2. * bar_size.x + 3. * LAYOUT.margin {
            map_area.min.x += bar_size.x + LAYOUT.margin;
        }
        self.chart
            .paint(ui, map_area, theme, &self.catalog, self.index, &self.frame);
        while let Some(file) = self.chart.requested.pop() {
            self.source.chart(self.placement(), file, self.inbox.clone());
        }
        self.header(ui, skin, area, device);
        if let Some(id) = self.panel {
            let height = (dock.top() - area.top() - skin.gap).min(LAYOUT.compact_controls_height);
            let bounds = Rect::from_min_size(
                dock.left_top() - vec2(0., height + skin.gap),
                vec2(bar_size.x, height.max(1.)),
            );
            self.show_panel(ui, skin, display, id, bounds);
        }
        let mut tabs = skin.card(ui, "dock", dock);
        let areas = skin.strip(&mut tabs, 4);
        for (id, rect) in [Id::Controls, Id::Instruments, Id::Settings, Id::Menu]
            .into_iter()
            .zip(areas)
        {
            if skin
                .button_at(&tabs, rect, id.widget().label, self.panel == Some(id))
                .clicked()
            {
                self.toggle(id);
            }
        }
        ui.ctx()
            .request_repaint_after(Duration::from_millis(if self.paused || self.failed {
                125
            } else {
                16
            }));
    }

    fn header(&mut self, ui: &mut Ui, skin: Skin, area: Rect, device: &str) {
        let height = if self.collapsed {
            skin.row
        } else {
            skin.row * 3.4
        };
        let rect = Rect::from_min_size(
            area.min,
            vec2(
                area.width().min(LAYOUT.heading_width),
                height + 2. * LAYOUT.panel_inset,
            ),
        );
        let mut card = skin.card(ui, "vessel", rect);
        let pos = skin.strip(&mut card, 2);
        let entry = self.placement();
        let text = format!("{} · {}", entry.entity, entry.world_id());
        skin.label(&card, pos[0], &text, false);
        if skin
            .button_at(&card, pos[1], &Id::Minimize.caption(self.collapsed), false)
            .clicked()
        {
            self.collapsed = !self.collapsed;
        }
        if self.collapsed {
            return;
        }
        let info = if !self.state.is_empty() {
            &self.state
        } else {
            &self.frame.status
        };
        skin.text(&mut card, info, skin.theme.accent);
        let mode = if self.paused {
            Id::Pause.widget().label
        } else {
            device
        };
        skin.text(
            &mut card,
            format!("{}   ·   {mode}", self.placement().spawn),
            skin.theme.muted,
        );
    }

    fn show_panel(&mut self, ui: &mut Ui, skin: Skin, display: &mut Display, id: Id, rect: Rect) {
        let mut card = skin.card(ui, "panel", rect);
        let title = skin.strip(&mut card, 2);
        skin.label(&card, title[0], id.widget().label, true);
        if skin
            .button_at(&card, title[1], Id::Close.widget().label, false)
            .clicked()
        {
            self.toggle(id);
            return;
        }
        ScrollArea::vertical()
            .id_salt(id.widget().label)
            .show(&mut card, |ui| match id {
                Id::Controls => self.commands(ui, skin),
                Id::Instruments => self.readouts(ui, skin),
                Id::Settings => self.settings(ui, skin, display),
                Id::Menu => self.menu(ui, skin),
                _ => (),
            });
    }

    fn commands(&mut self, ui: &mut Ui, skin: Skin) {
        if self.controls.shortcuts.is_empty() {
            skin.text(ui, &self.state, skin.theme.muted);
        }
        let mut changes = Vec::new();
        for (i, row) in self.controls.shortcuts.iter().enumerate() {
            if row.buttons.is_empty() {
                continue;
            }
            skin.text(ui, &row.label, skin.theme.text);
            ui.push_id(i, |ui| {
                let strip = skin.strip(ui, row.buttons.len());
                for (j, (button, rect)) in row.buttons.iter().zip(strip).enumerate() {
                    let active = button.keys.iter().all(|code| self.held.contains_key(code));
                    let hit = skin.button_at(ui, rect, &button.label, active);
                    let source = format!("touch/{i}/{j}");
                    let down = hit.is_pointer_button_down_on();
                    let held = button.keys.iter().any(|key| {
                        self.held
                            .get(key)
                            .is_some_and(|owners| owners.contains(&source))
                    });
                    if hit.clicked() && !held {
                        changes.push((source.clone(), button.keys.clone(), true));
                    }
                    if held != down || hit.clicked() {
                        changes.push((source, button.keys.clone(), down));
                    }
                }
            });
        }
        for (source, keys, down) in changes {
            for key in keys {
                self.press(&source, &key, down);
            }
        }
    }

    fn readouts(&mut self, ui: &mut Ui, skin: Skin) {
        if self.show_position && let [east, north, up, ..] = self.frame.poses.as_slice() {
            skin.text(
                ui,
                crate::instruments::position_text(*east, *north, *up),
                skin.theme.text,
            );
        }
        if let Some([x, y]) = self.frame.forward() {
            skin.text(
                ui,
                format!(
                    "{}   {:03.0}°",
                    Id::Compass.widget().label,
                    x.atan2(y).to_degrees().rem_euclid(360.)
                ),
                skin.theme.accent,
            );
        }
        if skin.button(ui, Id::Telemetry.widget().label, self.telemetry) {
            self.telemetry = !self.telemetry;
        }
        if self.telemetry {
            if !self.detail.is_empty() {
                skin.text(ui, &self.detail, skin.theme.muted);
            }
            if skin.button(ui, Id::TelemetryPosition.widget().label, self.show_position) {
                self.show_position = !self.show_position;
            }
            if !self.motors.is_empty()
                && skin.button(ui, Id::TelemetryMotors.widget().label, self.show_motors)
            {
                self.show_motors = !self.show_motors;
            }
            if self.show_motors && !self.motors.is_empty() {
                skin.text(ui, &self.motors, skin.theme.muted);
            }
            if self.show_motors && !self.frame.swept.is_empty() {
                skin.text(
                    ui,
                    format!("{} moving links", self.frame.swept.len()),
                    skin.theme.muted,
                );
            }
        }
        ui.collapsing(Id::Timeline.widget().label, |ui| self.meter.show(ui, skin));
    }

    fn settings(&mut self, ui: &mut Ui, skin: Skin, display: &mut Display) {
        if skin.button(ui, DIALOG.label, false) {
            self.blur();
            display.edit();
            ui.ctx().request_repaint();
        }
        skin.text(ui, Id::Speed.widget().label, skin.theme.muted);
        let speeds = Id::Speed.widget().choices;
        for row in speeds.chunks(4) {
            let rects = skin.strip(ui, row.len());
            for (choice, rect) in row.iter().zip(rects) {
                if skin
                    .button_at(ui, rect, choice.label, self.speed == choice.value)
                    .clicked()
                {
                    self.speed = choice.value;
                    self.send_speed();
                }
            }
        }
        skin.text(ui, Id::Map.widget().label, skin.theme.muted);
        let pos = skin.strip(ui, 4);
        if skin.button_at(ui, pos[0], STYLE.zoom_out, false).clicked() {
            self.chart.view.zoom(-1);
        }
        if skin
            .button_at(ui, pos[1], STYLE.fit, self.chart.view.fitted())
            .clicked()
        {
            self.chart.view = View::default();
        }
        if skin
            .button_at(ui, pos[2], STYLE.follow, self.chart.view.follow)
            .clicked()
        {
            self.chart.view = View::track();
        }
        if skin.button_at(ui, pos[3], STYLE.zoom_in, false).clicked() {
            self.chart.view.zoom(1);
        }
    }

    fn menu(&mut self, ui: &mut Ui, skin: Skin) {
        if skin.button(ui, &Id::Pause.caption(self.paused), self.paused) {
            self.pause();
        }
        if skin.button(ui, Id::Respawn.widget().label, false) {
            self.reset();
        }
        skin.text(ui, Id::Spawn.widget().label, skin.theme.muted);
        let next = self
            .catalog
            .spawns(self.index)
            .enumerate()
            .find_map(|(at, (index, entry))| {
                let label = format!("{}   {}", at + 1, entry.spawn);
                skin.button(ui, &label, index == self.index)
                    .then_some(index)
            });
        if let Some(index) = next {
            self.switch(index);
        }
    }
}
