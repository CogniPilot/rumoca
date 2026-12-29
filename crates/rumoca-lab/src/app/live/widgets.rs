use super::{DIALOG, Theme};
use super::super::dialog::{fitted, frame, target};
use crate::actions::LAYOUT;
use egui::{Align2, Color32, FontId, Rect, Response, RichText, Sense, Stroke, StrokeKind, Ui, UiBuilder, vec2};

#[derive(Clone, Copy)]
pub(super) struct Skin {
    pub theme: &'static Theme,
    pub font: f32,
    pub row: f32,
    pub gap: f32,
}

impl Skin {
    pub fn new(theme: &'static Theme, scale: f32, compact: bool) -> Self {
        let target = if compact { DIALOG.target } else { LAYOUT.tab_height };
        Self {theme, font: DIALOG.font_size * scale, row: target.max(25. * scale), gap: DIALOG.compact_gap}
    }

    pub fn text(self, ui: &mut Ui, text: impl Into<String>, color: Color32) {
        ui.label(RichText::new(text).size(self.font).color(color));
    }

    pub fn strip(self, ui: &mut Ui, count: usize) -> Vec<Rect> {
        let w = ui.available_width();
        let (rect, _) = ui.allocate_exact_size(vec2(w,self.row), Sense::hover());
        let stride = (w + self.gap) / count as f32;
        (0..count).map(|i| Rect::from_min_size(
            rect.min + vec2(i as f32*stride,0.),vec2((stride-self.gap).max(1.), self.row)
        )).collect()
    }

    pub fn label(self, ui:&Ui, rect:Rect, text:&str, active:bool) {
        let p = ui.painter();
        p.text(rect.center(),Align2::CENTER_CENTER,text,
            FontId::proportional(fitted(p,text,self.font,rect.width()-8.)),
            if active {self.theme.accent} else {self.theme.text});
    }

    pub fn button_at(self, ui:&Ui, rect:Rect, text:&str, active:bool) -> Response {
        let id = ui.scope_id().with(text);
        let response = target(ui, rect, id, text);
        frame(ui,rect,self.theme,active,response.hovered() || response.is_pointer_button_down_on());
        self.label(ui,rect,text,active);
        response
    }

    pub fn button(self,ui:&mut Ui,text:&str,active:bool)->bool {
        let area=self.strip(ui,1)[0];
        self.button_at(ui,area,text,active).clicked()
    }

    pub fn card(self, ui:&mut Ui, name:&str, rect:Rect) -> Ui {
        let t=self.theme;
        let p=ui.painter();
        p.rect_filled(rect.translate(vec2(0.,3.)),12.,Color32::from_black_alpha(35));
        p.rect(rect,12.,t.panel,Stroke::new(1.,t.line),StrokeKind::Inside);
        let body = rect.shrink(LAYOUT.panel_inset);
        let mut panel=ui.new_child(UiBuilder::new().id_salt(name).max_rect(body));
        panel.set_clip_rect(body.intersect(ui.clip_rect()));
        panel.spacing_mut().item_spacing=vec2(self.gap,self.gap);
        panel.visuals_mut().override_text_color=Some(t.text);
        panel
    }
}
