//! Find a connected track across aerial tile boundaries and project its
//! Modelica markings onto the exact terrain lattice beneath the field.
use super::{
    Region, glb,
    surface::{EXTENT, Grid, Surface},
    vehicles::{Survey, envelope, flood},
};
use crate::rules::{sport_evidence, sport_layout, sport_paint};
use anyhow::Result;
use glam::{Vec2, vec2};
use image::{ExtendedColorType, ImageEncoder, codecs::png::PngEncoder};
use serde_json::{Value, json};
use std::{fs, path::Path};

struct Field {
    center: Vec2,
    axis: Vec2,
    span: Vec2,
    pitch: Vec2,
    radius: f32,
    band: f32,
    lanes: f32,
    margin: f32,
    lift: f32,
}

fn rgb(s: &Survey, p: Vec2) -> [u8; 3] {
    s.image.get_pixel(p.x.round() as u32, p.y.round() as u32).0
}

// Compare the red channel on each candidate white line with the adjacent
// green turf. Pool both opposing lines to suppress isolated objects.
fn stripe(s: &Survey, p: Vec2, axis: Vec2, low: f32, high: f32) -> (f32, f32) {
    let line = |k: i32| {
        let mut sum = 0.;
        for side in [-1., 1.] {
            let start = p + axis * (k as f32 * side);
            for j in -50..=50 {
                sum += f32::from(rgb(s, start + axis.perp() * j as f32)[0]);
            }
        }
        sum / 202.
    };
    let lo = (low / s.meters).ceil() as i32;
    let hi = (high / s.meters).floor() as i32;
    (lo..=hi)
        .map(|k| {
            (
                k as f32 * s.meters,
                line(k) - 0.5 * (line(k - 3) + line(k + 3)),
            )
        })
        .max_by(|a, b| a.1.total_cmp(&b.1))
        .unwrap_or_default()
}

impl Field {
    fn fit(s: &Survey, group: &[usize]) -> Option<Self> {
        let size = s.image.width() as usize;
        let (center, axis, pixels) = envelope(group, size);
        let span = pixels * s.meters;
        let area = group.len() as f32 * s.meters * s.meters;
        let layout = |turf, end, side| {
            sport_layout::evaluate([area, span.x, span.y, turf, end, side].map(f64::from))
                .map(|x| x as f32)
        };
        let [candidate, _, end_low, end_high, side_low, side_high, ..] = layout(0., 0., 0.);
        // Bound all colour and contrast probes, including the flank samples.
        let limit = pixels.length() * 0.5;
        if candidate == 0.
            || center.min_element() < limit
            || center.max_element() >= size as f32 - limit
        {
            return None;
        }
        let mut green = 0.;
        for i in -8..=8 {
            for j in -8..=8 {
                let probe =
                    center + (axis * i as f32 * pixels.x + axis.perp() * j as f32 * pixels.y) / 32.;
                green += sport_evidence::evaluate(rgb(s, probe).map(f64::from))[1];
            }
        }
        let (goal, end) = stripe(s, center, axis, end_low, end_high);
        let (touch, side) = stripe(s, center, axis.perp(), side_low, side_high);
        let [_, accept, _, _, _, _, radius, band, lanes, margin, lift] =
            layout((green / 289.) as f32, end, side);
        (accept > 0.).then_some(Self {
            center: (center + 0.5 - size as f32 * 0.5) * s.meters,
            axis,
            span,
            pitch: vec2(goal, touch),
            radius,
            band,
            lanes,
            margin,
            lift,
        })
    }

    fn detect(s: &Survey) -> Vec<Self> {
        let mut mask = s.mask(|c| sport_evidence::evaluate(c)[0] as u8);
        let mut group = Vec::new();
        let mut fields = Vec::new();
        for i in 0..mask.len() {
            if mask[i] == 0 {
                continue;
            }
            flood(&mut mask, s.image.width() as usize, i, &mut group);
            if let Some(field) = Self::fit(s, &group) {
                fields.push(field);
            }
        }
        fields
    }

    fn color(&self, p: Vec2) -> [u8; 4] {
        sport_paint::evaluate(
            [
                p.x,
                p.y,
                self.span.x,
                self.span.y,
                self.radius,
                self.band,
                self.lanes,
                self.pitch.x,
                self.pitch.y,
            ]
            .map(f64::from),
        )
        .map(|v| v.round() as u8)
    }

    fn texture(&self, span: Vec2) -> Result<Vec<u8>> {
        let w = 2048_u32;
        let h = (w as f32 * span.y / span.x).round() as u32;
        let mut rgba = Vec::with_capacity((w * h * 4) as usize);
        let step = span / vec2(w as f32, h as f32);
        for j in 0..h {
            for i in 0..w {
                let p = (vec2(i as f32, j as f32) + 0.5) * step - 0.5 * span;
                rgba.extend(self.color(p));
            }
        }
        let mut png = Vec::new();
        PngEncoder::new(&mut png).write_image(&rgba, w, h, ExtendedColorType::Rgba8)?;
        Ok(png)
    }

    fn append(&self, grid: &Grid, doc: &mut Value, bin: &mut Vec<u8>) -> Result<()> {
        let span = self.span + 2. * self.margin;
        let half = (self.axis.abs() * span.x + self.axis.perp().abs() * span.y) * 0.5;
        let cell = |p: Vec2| {
            ((p / grid.size + 0.5) * EXTENT as f32).clamp(Vec2::ZERO, Vec2::splat(EXTENT as f32))
        };
        let bounds = [
            cell(self.center - half).floor(),
            cell(self.center + half).ceil(),
        ]
        .map(|p| p.to_array().map(|v| v as usize));
        let surface = Surface::rectangle(grid, bounds, self.lift, |_, [x, _, z]| {
            let p = vec2(x, z) - self.center;
            (vec2(p.dot(self.axis), self.axis.perp_dot(p)) / span + 0.5).to_array()
        });
        let material = surface.append(
            &self.texture(span)?,
            "Running track and pitch",
            "image/png",
            doc,
            bin,
        )?;
        doc["materials"][material]["alphaMode"] = json!("MASK");
        Ok(())
    }
}

pub(super) fn export(region: &Region, dir: &Path, grid: &Grid, path: &Path) -> Result<()> {
    let fields = Field::detect(&Survey::read(region, dir)?);
    if fields.is_empty() {
        return Ok(());
    }
    let mut doc = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{}]});
    let mut bin = Vec::new();
    for field in fields {
        field.append(grid, &mut doc, &mut bin)?;
    }
    fs::write(path, glb::encode(&mut doc, &bin)?)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use image::{Rgb, RgbImage};

    #[test]
    fn detect_painted_pitch_and_reject_unmarked_green_inside_same_track() {
        let survey = |lines: bool| Survey {
            image: RgbImage::from_fn(641, 641, |x, y| {
                let x = (f64::from(x) - 320.) * 0.25;
                let y = (f64::from(y) - 320.) * 0.25;
                let [r, g, b, a] = sport_paint::evaluate([x, y, 126., 78., 31.2, 5., 4., 47., 25.]);
                if a == 0. {
                    Rgb([125, 125, 125])
                } else if !lines && b > 200. {
                    Rgb([63, 111, 57])
                } else {
                    Rgb([r as u8, g as u8, b as u8])
                }
            }),
            meters: 0.25,
        };
        let fields = Field::detect(&survey(true));
        assert_eq!(fields.len(), 1);
        let field = &fields[0];
        assert!(field.center.length() < 0.5 && field.pitch.distance(vec2(47., 25.)) < 0.5);
        assert_eq!(field.lanes, 4.);
        assert_eq!(field.color(field.span * 0.5)[3], 0);
        for p in [
            vec2(9.15, 0.),
            vec2(0., 17.),
            vec2(47. - 16.5, 0.),
            vec2(47. - 5.5, 4.),
        ] {
            assert!(field.color(p)[2] > 200);
        }
        assert!(Field::detect(&survey(false)).is_empty());
    }
}
