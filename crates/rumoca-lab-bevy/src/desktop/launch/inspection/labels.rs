use super::{Canvas, Id, Set, Tint, View, WAVE_KEY, WaveView, inspection};
use bevy::prelude::*;

pub(super) struct Tag {
    pub position: Vec2,
    pub key: (&'static str, usize),
    pub tint: Tint,
    pub caption: String,
    pub measured: bool,
}

impl View<'_> {
    pub(super) fn annotate(&mut self, image: &mut Canvas, selected: Option<(&str, usize)>) {
        let nearest = self.hits.hover();
        for tag in &self.labels {
            let hovered = Some(tag.key) == nearest;
            let selected = Some(tag.key) == selected;
            if hovered || selected {
                let style = super::inspection::style(0, false, selected, hovered);
                super::marker(image, tag.position, tag.tint, &style);
            }
        }
        // Reserve room for the inspected point before placing the general labels.
        let priority = |tag: &Tag| {
            if Some(tag.key) == selected {
                0
            } else if Some(tag.key) == nearest {
                1
            } else if tag.measured {
                2
            } else {
                3
            }
        };
        self.labels.sort_by_key(priority);
        let all = self.settings.layer(Id::PartLabels);
        let mut occupied = vec![];
        for tag in &self.labels {
            let pinned = priority(tag) < 2;
            if !pinned && !all {
                break;
            }
            let text_width = (tag.caption.chars().count() * 8) as f32;
            if let Some(area) =
                inspection::label(tag.position.to_array(), image.size(), text_width, &occupied)
            {
                tag.draw(image, &area, pinned);
                occupied.push(area);
            }
        }
    }
}

impl Tag {
    fn draw(&self, image: &mut Canvas, area: &inspection::Label, pinned: bool) {
        let (x, y) = (area.u as i32, area.v as i32);
        let tint = if pinned { [255; 4] } else { self.tint };
        image.line(self.position.to_array(), [area.lineX, area.lineY], 1., tint);
        image.rect(x, y, area.w as i32, area.h as i32, [6, 27, 40, 235]);
        image.rect(x, y, area.bar as i32, area.h as i32, tint);
        image.text(area.centerX, area.centerY, 10., [255; 4], &self.caption);
    }
}

pub(super) fn wake_key(image: &mut Canvas, [low, high]: [f32; 2], mode: WaveView) {
    let k = &WAVE_KEY;
    let entries: &[_] = if mode.contours {
        &[k.trough, k.crest]
    } else if mode.wind && mode.swell {
        &[k.wind, k.swell, k.near]
    } else {
        &[k.sink, k.source]
    };
    let width = image.size()[0];
    let key = inspection::legend(width, 0, entries.len());
    if key.visible == 0. {
        return;
    }
    let line = format!("{}  {low:.2} to {high:.2} {}", k.heading, k.unit);
    image.rect(
        key.x as i32,
        key.y as i32,
        key.w as i32,
        key.h as i32,
        [6, 27, 40, 229],
    );
    image.text(
        key.center,
        key.titleY,
        9.,
        [255; 4],
        &line.to_ascii_uppercase(),
    );
    for (i, ink) in entries.iter().enumerate() {
        let mut tint = ink.rgba;
        tint[3] = 255;
        let cx = inspection::legend(width, i, entries.len()).swatch;
        image.text(cx, key.swatchY, 10., tint, &ink.label.to_ascii_uppercase());
    }
}

pub(super) fn inspection_caption(lines: &Set, values: &[f32], row: usize, col: usize) -> String {
    let mut name = if let Some(label) = lines
        .names
        .split(',')
        .nth(row)
        .filter(|label| !label.is_empty())
    {
        label.to_uppercase()
    } else if lines.strips > 1 {
        format!("{} {}", lines.caption.to_uppercase(), row + 1)
    } else {
        lines.caption.to_uppercase()
    };
    if lines.layout != "vectors" && lines.knots > 1 {
        name.push_str(&format!("/{}", col + 1));
    }
    if let Some(value) = values.get(row) {
        if value.is_finite() {
            name.push_str(&format!("  {value:.1} {}", lines.display_unit));
        } else {
            name.push_str("  -");
        }
    }
    name
}
