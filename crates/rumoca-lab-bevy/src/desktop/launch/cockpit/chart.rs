//! Project survey quads and annotations in the same order as the browser display.
use super::{super::catalog::Item, texture::Background};
use bevy::prelude::*;
use rumoca_lab::{
    chart::{ChartImage, Projection, STYLE, layer},
    deck::{ChartView, Image as Canvas, display_chart, display_point},
};
use std::collections::BTreeMap;

#[derive(Default)]
pub(super) struct Backdrop {
    tiles: BTreeMap<&'static str, Handle<Image>>,
}

fn rectangle(bounds: ChartImage, center: Vec2, radius: f32) -> Option<[f32; 4]> {
    let project = |e: f32, n: f32| {
        let point = display_point(
            e.into(),
            n.into(),
            center.x.into(),
            center.y.into(),
            radius.into(),
        )
        .ok()?;
        Some(Vec2::new(point[0] as f32, point[1] as f32))
    };
    let origin = project(bounds.west, bounds.north)?;
    let size = project(bounds.east, bounds.south)? - origin;
    Some([origin.x, origin.y, size.x, size.y])
}

impl Backdrop {
    pub(super) fn paint(
        &mut self,
        labels: &mut Canvas,
        world: &Item,
        server: &AssetServer,
        center: Vec2,
        ChartView {
            radius,
            rotation: angle,
        }: ChartView,
    ) -> Background {
        let mut background = Background::default();
        let Ok(values) = display_chart(angle.into(), radius.into(), STYLE.water) else {
            return background;
        };
        let [c, s, extent, r, g, b, sr, sg, sb, sa] = values[..] else {
            return background;
        };
        background.turn = [c, s].map(|v| v as f32);
        background.clear = [r, g, b, 1.].map(|v| v as f32);
        background.shade = [sr, sg, sb, sa].map(|v| v as f32);
        let Some(chart) = layer(&world.model) else {
            return background;
        };
        let view = Projection::moving_map(center.into(), extent as f32, 0.);
        for bounds in view.visible_images(chart) {
            let Some((_, file)) = world.charts.iter().find(|(b, _)| b.file == bounds.file) else {
                continue;
            };
            let Some(rect) = rectangle(bounds, center, radius) else {
                continue;
            };
            let handle = self
                .tiles
                .entry(bounds.file)
                .or_insert_with(|| server.load(file.clone()));
            background.tiles.push((handle.id(), rect));
        }
        background.tiles.reverse();
        chart.annotate(labels, center.into(), radius, angle);
        background
    }
}
