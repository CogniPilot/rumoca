//! Chart background and tracks share the session's ENU projection.
use super::{Catalog, Frame, Theme};
use crate::chart::{Projection, STYLE, View, layer};
use egui::{
    Align2, Color32, ColorImage, FontId, Rect, Sense, Stroke, TextureHandle, TextureOptions, Ui,
    pos2, vec2,
};

#[derive(Default)]
pub(super) struct Chart {
    pub view: View,
    images: std::collections::BTreeMap<&'static str, Raster>,
    pub requested: Vec<&'static str>,
}

#[derive(Default)]
struct Raster {
    pixels: Option<ColorImage>,
    texture: Option<TextureHandle>,
}

impl Chart {
    pub fn load(&mut self, file: &'static str, bytes: Vec<u8>) {
        let Ok(image) = image::load_from_memory(&bytes) else {
            return;
        };
        let tile = self.images.entry(file).or_default();
        tile.pixels = Some(ColorImage::from_rgba_unmultiplied(
            [image.width() as usize, image.height() as usize],
            &image.to_rgba8(),
        ));
        tile.texture = None;
    }

    pub fn release(&mut self) {
        for image in self.images.values_mut() {
            image.texture = None;
        }
    }

    fn background(
        &mut self,
        ui: &Ui,
        rect: Rect,
        projection: Projection,
        layer: &crate::chart::Layer,
    ) {
        let painter = ui.painter_at(rect);
        let [_, r, g, b] = STYLE.water.to_be_bytes();
        painter.rect_filled(rect, 0., Color32::from_rgb(r, g, b));
        let visible: Vec<_> = projection.visible_images(layer).collect();
        let screen = |p| rect.min + egui::Vec2::from(projection.project(p));
        for map in visible.into_iter().rev() {
            let tile = self.images.entry(map.file).or_insert_with(|| {
                self.requested.push(map.file);
                Raster::default()
            });
            let Some(pixels) = &tile.pixels else { continue };
            let image = tile.texture.get_or_insert_with(|| {
                ui.ctx()
                    .load_texture(map.file, pixels.clone(), TextureOptions::LINEAR)
            });
            painter.image(
                image.id(),
                Rect::from_two_pos(screen([map.west, map.north]), screen([map.east, map.south])),
                Rect::from_min_max(pos2(0., 0.), pos2(1., 1.)),
                Color32::WHITE,
            );
        }
    }

    pub fn paint(
        &mut self,
        ui: &mut Ui,
        rect: Rect,
        t: &Theme,
        pack: &Catalog,
        index: usize,
        frame: &Frame,
    ) {
        let entry = &pack.placements[index];
        let here = frame.point().unwrap_or_else(|| entry.point());
        let size = [rect.width(), rect.height()];
        let layer = layer(&entry.world);
        let projection = Projection::new(
            pack.spawns(index).map(|(_, p)| p.point()),
            here,
            size,
            self.view,
            layer,
        );
        let hit = ui.interact(rect, ui.scope_id().with("chart"), Sense::drag());
        if hit.dragged() {
            self.view.pan(projection, hit.drag_delta().into());
        }
        if let Some(at) = hit.hover_pos() {
            let wheel = ui.input(|i| i.smooth_scroll_delta.y);
            if wheel != 0. {
                self.view.wheel(projection, (at - rect.min).into(), wheel);
            }
        }
        let p = ui.painter_at(rect);
        p.rect_filled(rect, 0., t.canvas);
        let screen = |point| rect.min + egui::Vec2::from(projection.project(point));
        if let Some(layer) = layer {
            self.background(ui, rect, projection, layer);
        }
        let anchors = pack
            .spawns(index)
            .map(|(_, point)| projection.project(point.point()))
            .collect::<Vec<_>>();
        let tags = projection.labels(&anchors);
        if let Some(map) = layer {
            for name in map.landmarks {
                if let Some([u, v]) = projection.landmark(name, &tags) {
                    let mid = rect.min + vec2(u, v);
                    p.rect_filled(
                        Rect::from_center_size(mid, vec2(name.width(), 18.)),
                        3.,
                        t.panel,
                    );
                    p.text(
                        mid,
                        Align2::CENTER_CENTER,
                        name.label,
                        FontId::proportional(12.),
                        t.text,
                    );
                }
            }
        }
        for (i, (&anchor, tag)) in anchors.iter().zip(tags).enumerate() {
            let xy = rect.min + egui::Vec2::from(tag);
            p.line_segment(
                [rect.min + egui::Vec2::from(anchor), xy],
                Stroke::new(1.5, t.accent),
            );
            p.circle_filled(xy, STYLE.marker_size * 0.5, t.accent);
            p.text(
                xy,
                Align2::CENTER_CENTER,
                i + 1,
                FontId::monospace(12.),
                t.on_accent,
            );
        }
        let pos = screen(here);
        if let Some([x, y]) = frame.forward() {
            p.line_segment([pos, pos + vec2(x, -y) * 24.], Stroke::new(3., t.highlight));
        }
        p.circle(
            pos,
            STYLE.position_size * 0.5,
            t.highlight,
            Stroke::new(2., t.panel),
        );
    }
}
