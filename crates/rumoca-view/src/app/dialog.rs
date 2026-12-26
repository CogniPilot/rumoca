use super::description::{Action, DIALOG, FIELDS, Field, Kind, Settings, THEMES, Theme};
use egui::{
    Align2, Color32, CursorIcon, FontId, Id, Key, Painter, Pos2, Rect, Response, Role, Sense,
    Shape, Stroke, StrokeKind, Ui, WidgetInfo, pos2, vec2,
};

pub struct Display {
    pub applied: Settings,
    pub draft: Option<Settings>,
    pub notice: String,
}
impl Default for Display {
    fn default() -> Self {
        let applied = super::store::load()
            .filter(Settings::supported)
            .unwrap_or_default();
        Self {
            draft: Some(applied.clone()),
            applied,
            notice: String::new(),
        }
    }
}

fn target(ui: &Ui, r: Rect, id: Id, label: &str) -> Response {
    let hit = ui
        .interact(r, id, Sense::click())
        .on_hover_cursor(CursorIcon::PointingHand);
    hit.widget_info(|| WidgetInfo::labeled(Role::Button, true, label));
    if hit.has_focus() {
        ui.painter().rect_stroke(
            r.expand(3.),
            10.,
            Stroke::new(2., ui.visuals().strong_text_color()),
            StrokeKind::Outside,
        );
        if hit.gained_focus() {
            hit.scroll_to_me(None);
        }
    }
    hit
}

fn label(p: &Painter, at: Pos2, align: Align2, name: &str, size: f32, color: Color32) {
    p.text(at, align, name, FontId::proportional(size), color);
}

fn tile(p: &Painter, r: Rect, t: &Theme) {
    p.rect_filled(r, 5., t.canvas);
    let path = (0..=54)
        .map(|i| {
            let f = i as f32 / 54.;
            pos2(
                r.left() + f * r.width(),
                r.top() + r.height() * (0.57 + 0.22 * (8. * f).cos() + 0.083 * (20. * f).sin()),
            )
        })
        .collect::<Vec<_>>();
    for i in 1..4 {
        let x = r.left() + r.width() * i as f32 / 4.;
        p.vline(x, r.y_range(), Stroke::new(1., t.line.gamma_multiply(0.45)));
    }
    let dot = path[34];
    p.add(Shape::line(path, Stroke::new(2., t.accent)));
    p.circle_filled(dot, 3.7, t.highlight);
}

fn frame(ui: &Ui, r: Rect, t: &Theme, active: bool, over: bool) {
    ui.painter().rect(
        r,
        9.,
        if active {
            t.accent.gamma_multiply(0.12)
        } else if over {
            t.field
        } else {
            t.panel
        },
        Stroke::new(
            if active { 2. } else { 1. },
            if active || over { t.accent } else { t.line },
        ),
        StrokeKind::Inside,
    );
}

fn theme_choices(ui: &mut Ui, s: &mut Settings, width: f32, font: f32, compact: bool) {
    let t = s.colors();
    let buttons = THEMES;
    let gap = DIALOG.gap * 0.75;
    let h = if compact {
        DIALOG.target
    } else {
        font * 1.5 + 63.
    };
    let (row, _) = ui.allocate_exact_size(vec2(width, h), Sense::hover());
    let w = (width - gap * (buttons.len() - 1) as f32) / buttons.len() as f32;
    for (i, opt) in buttons.iter().enumerate() {
        let r = Rect::from_min_size(row.min + vec2(i as f32 * (w + gap), 0.), vec2(w, h));
        let hit = target(ui, r, Id::unique(("theme", opt.value)), opt.label);
        let on = opt.value == s.theme;
        frame(ui, r, t, on, hit.hovered());
        let center = if compact {
            r.center()
        } else {
            tile(
                ui.painter(),
                Rect::from_min_size(r.min + vec2(7., 7.), vec2(w - 14., 42.)),
                opt,
            );
            pos2(r.center().x, r.center().y + 24.)
        };
        let size = font.min((w - 8.) * 0.255);
        label(
            ui.painter(),
            center,
            Align2::CENTER_CENTER,
            opt.label,
            size,
            if on { t.accent } else { t.text },
        );
        if on {
            let x = r.center_bottom();
            ui.painter().line_segment(
                [x - vec2(10., 1.), x + vec2(10., -1.)],
                Stroke::new(3., t.accent),
            );
        }
        if hit.clicked() {
            s.theme = opt.value.into();
        }
    }
}
fn choices(
    ui: &mut Ui,
    kind: &str,
    value: &mut String,
    buttons: &[super::description::OptionLabel],
    t: &Theme,
    width: f32,
    font: f32,
) {
    let (row, _) = ui.allocate_exact_size(vec2(width, DIALOG.target), Sense::hover());
    let w = row.width() / buttons.len() as f32;
    ui.painter().rect_filled(row, 9., t.canvas);
    for (i, opt) in buttons.iter().enumerate() {
        let r = Rect::from_min_size(row.min + vec2(i as f32 * w, 0.), vec2(w, row.height()));
        let hit = target(ui, r, Id::unique((kind, opt.value)), opt.label);
        let on = opt.value == *value;
        if on || hit.hovered() {
            ui.painter()
                .rect_filled(r.shrink(3.), 7., if on { t.accent } else { t.field });
        }
        label(
            ui.painter(),
            r.center(),
            Align2::CENTER_CENTER,
            opt.label,
            font,
            if on { t.on_accent } else { t.text },
        );
        if hit.clicked() {
            *value = opt.value.into();
        }
    }
}

fn toggle(ui: &mut Ui, s: &mut Settings, name: &str, width: f32, font: f32) {
    let t = s.colors();
    let (r, _) = ui.allocate_exact_size(vec2(width, DIALOG.target), Sense::hover());
    let hit = target(ui, r, Id::unique("stats"), name);
    let p = ui.painter();
    label(p, r.left_center(), Align2::LEFT_CENTER, name, font, t.text);
    let track = Rect::from_center_size(r.right_center() - vec2(23., 0.), vec2(46., 26.));
    let edge = if hit.hovered() { t.accent } else { t.muted };
    p.rect(
        track,
        13.,
        if s.stats { t.accent } else { t.field },
        Stroke::new(1., if s.stats { t.accent } else { edge }),
        StrokeKind::Inside,
    );
    p.circle_filled(
        track.center() + vec2(if s.stats { 10. } else { -10. }, 0.),
        9.,
        if s.stats { t.on_accent } else { edge },
    );
    if hit.clicked() {
        s.stats = !s.stats;
    }
}

fn actions(ui: &mut Ui, fields: &[&Field], t: &Theme, width: f32, font: f32) -> Option<Action> {
    let (line, _) = ui.allocate_exact_size(vec2(width, 1.), Sense::hover());
    ui.painter()
        .hline(line.x_range(), line.top(), Stroke::new(1., t.line));
    let (row, _) = ui.allocate_exact_size(vec2(width, DIALOG.target), Sense::hover());
    let gap = DIALOG.gap * 0.66;
    let n = fields.len() as f32;
    let w = ((width + gap) / n - gap).min(116.);
    let mut event = None;
    for (index, field) in fields.iter().enumerate() {
        let Kind::Action(action) = field.kind else {
            continue;
        };
        let primary = action == Action::Submit;
        let left = if action == Action::Reset {
            row.left()
        } else {
            row.right() - (n - index as f32) * (w + gap) + gap
        };
        let r = Rect::from_min_size(pos2(left, row.top()), vec2(w, row.height()));
        let hit = target(ui, r, Id::unique(("action", field.label)), field.label);
        let mut center = r.center();
        let color = if primary {
            ui.painter().rect_filled(
                r,
                9.,
                if hit.hovered() {
                    t.accent.gamma_multiply(0.85)
                } else {
                    t.accent
                },
            );
            t.on_accent
        } else if action == Action::Cancel {
            frame(ui, r, t, false, hit.hovered());
            t.text
        } else {
            center.x = r.left() + font * 1.32;
            if hit.hovered() { t.accent } else { t.muted }
        };
        label(
            ui.painter(),
            center,
            Align2::CENTER_CENTER,
            field.label,
            font,
            color,
        );
        let shortcut = Key::from_name(field.key).is_some_and(|key| {
            ui.input(|i| i.key_pressed(key))
                && (key != Key::Enter || ui.memory(|m| m.focused().is_none()))
        });
        if hit.clicked() || shortcut {
            event = Some(action)
        }
    }
    event
}

fn rows() -> impl Iterator<Item = &'static [&'static Field]> {
    FIELDS.chunk_by(|a, b| a.row == b.row)
}

fn form_height(font: f32, compact: bool) -> f32 {
    let mut height = font * 1.45 * 1.32;
    for row in rows() {
        height += match row[0].kind {
            Kind::Action(_) => 1. + DIALOG.target + 2. * DIALOG.gap,
            Kind::Stats => DIALOG.target + DIALOG.gap,
            kind => {
                let h = if matches!(kind, Kind::Theme) && !compact {
                    font * 1.5 + 63.
                } else {
                    DIALOG.target
                };
                font * 1.26 + h + 2. * DIALOG.gap
            }
        }
    }
    height
}

fn form(ui: &mut Ui, s: &mut Settings, width: f32, compact: bool) -> Option<Action> {
    let font = DIALOG.font_size * s.factor();
    let t = s.colors();
    ui.spacing_mut().item_spacing.y = DIALOG.gap;
    let title = font * 1.45;
    let (r, _) = ui.allocate_exact_size(vec2(width, title * 1.32), Sense::hover());
    label(
        ui.painter(),
        r.left_center(),
        Align2::LEFT_CENTER,
        DIALOG.label,
        title,
        t.text,
    );
    let mut event = None;
    for row in rows() {
        let field = row[0];
        match field.kind {
            Kind::Action(_) => {
                event = actions(ui, row, t, width, font).or(event);
            }
            Kind::Stats => toggle(ui, s, field.label, width, font),
            kind => {
                let (r, _) = ui.allocate_exact_size(vec2(width, font * 1.26), Sense::hover());
                label(
                    ui.painter(),
                    r.left_center(),
                    Align2::LEFT_CENTER,
                    field.label,
                    font,
                    t.muted,
                );
                match kind {
                    Kind::Theme => theme_choices(ui, s, width, font, compact),
                    Kind::Scale(opts) => choices(ui, "scale", &mut s.scale, opts, t, width, font),
                    Kind::Device(opts) => {
                        choices(ui, "device", &mut s.device, opts, t, width, font)
                    }
                    _ => unreachable!(),
                }
            }
        }
    }
    event
}

impl Display {
    pub fn current(&self) -> &Settings {
        self.draft.as_ref().unwrap_or(&self.applied)
    }
    pub fn edit(&mut self) {
        self.draft = Some(self.applied.clone());
        self.notice.clear();
    }
    pub fn show(&mut self, ui: &mut Ui) {
        let Some(settings) = &mut self.draft else {
            return;
        };
        let screen = ui.max_rect();
        let d = &DIALOG;
        let t = settings.colors();
        ui.visuals_mut().override_text_color = Some(t.text);
        let compact = screen.width() < 400. || screen.height() < 560.;
        let inset = if compact { d.inset * 0.58 } else { d.inset };
        let w = (d.width + (settings.factor() - 1.) * 160.)
            .min(screen.width() - 20.)
            .max(10.);
        let font = d.font_size * settings.factor();
        let h = (form_height(font, compact) + 2. * inset)
            .min(screen.height() - 20.)
            .max(10.);
        let card = Rect::from_center_size(screen.center(), vec2(w, h));
        let p = ui.painter();
        p.rect_filled(
            card.translate(vec2(0., 6.)).expand(3.),
            19.,
            Color32::from_black_alpha(30),
        );
        p.rect(
            card,
            16.,
            t.panel,
            Stroke::new(1., t.line),
            StrokeKind::Inside,
        );
        let inner = card.shrink(inset);
        let mut dialog = ui.new_child(egui::UiBuilder::new().max_rect(inner));
        let result = egui::ScrollArea::vertical()
            .auto_shrink([false, false])
            .show(&mut dialog, |ui| {
                form(ui, settings, ui.available_width(), compact)
            })
            .inner;
        if let Some(action) = result {
            match action {
                Action::Reset => self.draft = Some(Settings::default()),
                Action::Submit => {
                    self.applied = self.draft.take().unwrap();
                    self.notice = match super::store::save(&self.applied) {
                        Ok(()) => "Display saved".into(),
                        Err(_) => "Applied for this session".into(),
                    };
                }
                Action::Cancel => {
                    self.draft = None;
                }
            }
            ui.ctx().request_repaint();
        }
    }
}
