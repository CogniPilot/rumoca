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

pub(super) fn target(ui: &Ui, r: Rect, id: Id, label: &str) -> Response {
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

pub(super) fn frame(ui: &Ui, r: Rect, t: &Theme, active: bool, over: bool) {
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

fn swatch_height(font: f32, compact: bool) -> f32 {
    if compact {
        DIALOG.target
    } else {
        font * 1.5 + DIALOG.swatch_height
    }
}

pub(super) fn fitted(p: &Painter, label: &str, size: f32, width: f32) -> f32 {
    let measured = p
        .layout_no_wrap(label.into(), FontId::proportional(size), Color32::WHITE)
        .size();
    size * (width / measured.x.max(1.)).clamp(0.5, 1.)
}

fn theme_choices(ui: &mut Ui, s: &mut Settings, width: f32, font: f32, compact: bool) {
    let t = s.colors();
    let buttons = THEMES;
    let gap = DIALOG.gap * 0.75;
    let h = swatch_height(font, compact);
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
        let size = fitted(ui.painter(), opt.label, font, w - 8.);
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
            fitted(ui.painter(), opt.label, font, w - 8.),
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
    let w = ((width + gap) / n - gap).min(DIALOG.action_width);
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
            center.x = (r.left() + font * 1.32).min(r.center().x);
            if hit.hovered() { t.accent } else { t.muted }
        };
        label(
            ui.painter(),
            center,
            Align2::CENTER_CENTER,
            field.label,
            fitted(ui.painter(), field.label, font, w - 6.),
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

fn action_row(row: &[&Field]) -> bool {
    matches!(row[0].kind, Kind::Action(_))
}

pub(super) struct Layout {
    pub card: Rect,
    pub body: Rect,
    pub footer: Rect,
    pub compact: bool,
    pub inline: bool,
    gap: f32,
}

impl Layout {
    pub fn new(screen: Rect, scale: f32) -> Self {
        let d = &DIALOG;
        let compact = screen.width() < d.compact_width || screen.height() < d.compact_height;
        let inline = screen.width() >= d.inline_width && screen.height() < d.compact_height;
        let gap = if compact { d.compact_gap } else { d.gap };
        let inset = if compact { d.compact_inset } else { d.inset };
        let font = d.font_size * scale;
        let base = d.width + if inline { d.inline_label_width } else { 0. };
        let width = (base + (scale - 1.) * d.width / 3.).min(screen.width() - 2. * d.margin);
        let mut height = font * 1.45 * 1.32;
        let mut buttons = 0.;
        for row in rows() {
            if action_row(row) {
                buttons += 1. + 2. * gap + d.target;
            } else {
                height += match row[0].kind {
                    _ if inline => d.target + gap,
                    Kind::Stats => d.target + gap,
                    Kind::Theme => font * 1.26 + swatch_height(font, compact) + 2. * gap,
                    _ => font * 1.26 + d.target + 2. * gap,
                };
            }
        }
        // Leave one logical pixel per row for device-pixel rounding.
        let full_height = height + buttons + 2. * inset + rows().count() as f32;
        let height = full_height.min(screen.height() - 2. * d.margin);
        let card = Rect::from_center_size(screen.center(), vec2(width, height).max(vec2(1., 1.)));
        let inner = card.shrink(inset.min(card.width().min(card.height()) * 0.25));
        let mut body = inner;
        body.max.y = (inner.bottom() - buttons).max(inner.top());
        let mut footer = inner;
        footer.min.y = (body.bottom() + gap).min(inner.bottom());
        Self {
            card,
            body,
            footer,
            compact,
            inline,
            gap,
        }
    }
}

fn selector(ui: &mut Ui, kind: Kind, s: &mut Settings, width: f32, compact: bool) {
    let font = DIALOG.font_size * s.factor();
    let t = s.colors();
    match kind {
        Kind::Theme => theme_choices(ui, s, width, font, compact),
        Kind::Scale(opts) => choices(ui, "scale", &mut s.scale, opts, t, width, font),
        Kind::Device(opts) => choices(ui, "device", &mut s.device, opts, t, width, font),
        _ => {}
    }
}

fn form(ui: &mut Ui, s: &mut Settings, width: f32, layout: &Layout) {
    let font = DIALOG.font_size * s.factor();
    let t = s.colors();
    ui.spacing_mut().item_spacing.y = layout.gap;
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
    for field in FIELDS.iter() {
        match field.kind {
            Kind::Action(_) => {}
            Kind::Stats => toggle(ui, s, field.label, width, font),
            kind if layout.inline => {
                let (r, _) = ui.allocate_exact_size(vec2(width, DIALOG.target), Sense::hover());
                let col = (DIALOG.inline_label_width * s.factor()).min(width * 0.34);
                let size = fitted(ui.painter(), field.label, font, col - layout.gap);
                label(
                    ui.painter(),
                    r.left_center(),
                    Align2::LEFT_CENTER,
                    field.label,
                    size,
                    t.muted,
                );
                let inner = Rect::from_min_max(r.min + vec2(col, 0.), r.max);
                let mut input = ui.new_child(egui::UiBuilder::new().max_rect(inner));
                selector(&mut input, kind, s, inner.width(), true);
            }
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
                selector(ui, kind, s, width, layout.compact);
            }
        }
    }
}

fn content(ui: &mut Ui, settings: &mut Settings, layout: &Layout) -> Option<Action> {
    let mut body = ui.new_child(egui::UiBuilder::new().max_rect(layout.body));
    body.set_clip_rect(layout.body.intersect(ui.clip_rect()));
    egui::ScrollArea::vertical()
        .auto_shrink([false, false])
        .show(&mut body, |ui| {
            form(ui, settings, ui.available_width(), layout)
        });
    let mut footer = ui.new_child(egui::UiBuilder::new().max_rect(layout.footer));
    footer.spacing_mut().item_spacing.y = layout.gap;
    let mut event = None;
    for fields in rows().filter(|fields| action_row(fields)) {
        let width = layout.footer.width();
        let font = DIALOG.font_size * settings.factor();
        event = actions(&mut footer, fields, settings.colors(), width, font).or(event);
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
        let layout = Layout::new(ui.max_rect(), settings.factor());
        let card = layout.card;
        let t = settings.colors();
        ui.visuals_mut().override_text_color = Some(t.text);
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
        if let Some(action) = content(ui, settings, &layout) {
            match action {
                Action::Reset => self.draft = Some(Settings::default()),
                Action::Submit => {
                    let next = self.draft.take().unwrap();
                    self.notice = match super::store::save(&self.applied, &next) {
                        Ok(()) => "Display saved".into(),
                        Err(_) => "Applied for this session".into(),
                    };
                    self.applied = next;
                }
                Action::Cancel => {
                    self.draft = None;
                }
            }
            ui.ctx().request_repaint();
        }
    }
}
