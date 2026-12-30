//! Streamed boards use a smaller texture and two indexed antialias ramps.
//! A single atlas and draw call still serve the whole page.
use super::{Board, COLS, H, W};
use ab_glyph::{Font, FontRef, ScaleFont, point};
use anyhow::Result;
use image::{GrayImage, ImageFormat, Luma, Rgb, RgbImage};
use std::io::Cursor;

pub(super) enum Atlas {
    Full(RgbImage),
    Stream(GrayImage),
}

fn color(cinema: bool, coverage: f32) -> [u8; 3] {
    let bg = if cinema { [116, 14, 18] } else { [17, 36, 48] };
    std::array::from_fn(|k| {
        (bg[k] as f32 + coverage * ([255., 245., 215.][k] - bg[k] as f32)) as u8
    })
}

impl Atlas {
    pub(super) fn new(rows: u32, stream: bool) -> Self {
        if stream {
            Self::Stream(GrayImage::new(W * COLS / 2, H * rows / 2))
        } else {
            Self::Full(RgbImage::new(W * COLS, H * rows))
        }
    }

    pub(super) fn png(self) -> Result<Vec<u8>> {
        let mut out = Vec::new();
        match self {
            Self::Full(image) => image.write_to(&mut Cursor::new(&mut out), ImageFormat::Png)?,
            Self::Stream(image) => {
                let mut enc = png::Encoder::new(&mut out, image.width(), image.height());
                enc.set_color(png::ColorType::Indexed);
                enc.set_compression(png::Compression::Fast);
                enc.set_filter(png::Filter::NoFilter);
                enc.set_palette(
                    (0..256)
                        .flat_map(|i| color(i >= 128, (i % 128) as f32 / 127.))
                        .collect::<Vec<_>>(),
                );
                enc.write_header()?.write_image_data(&image)?;
            }
        }
        Ok(out)
    }

    fn ink(&mut self, x: u32, y: u32, cinema: bool, coverage: f32) {
        match self {
            Self::Full(image) => image.put_pixel(x, y, Rgb(color(cinema, coverage))),
            Self::Stream(image) => {
                let index = (u8::from(cinema) << 7) | (coverage * 127.).round() as u8;
                image.put_pixel(x, y, Luma([index]));
            }
        }
    }

    pub(super) fn paint(&mut self, font: &FontRef<'_>, board: &Board, at: [u32; 2]) {
        let cinema = board.cinema > 0.;
        let divisor = if matches!(self, Self::Stream(_)) {
            2
        } else {
            1
        };
        let [x, y] = at.map(|a| a / divisor);
        let (w, h) = (W / divisor, H / divisor);
        if cinema || divisor == 1 {
            for row in y..y + h {
                for col in x..x + w {
                    self.ink(col, row, cinema, 0.);
                }
            }
        }
        let scale = 1. / divisor as f32;
        let scaled = font.as_scaled(82. * scale);
        let advance = |c| scaled.h_advance(scaled.glyph_id(c)) + 1.8 * scale;
        let width = board.title.chars().map(advance).sum::<f32>();
        let factor = w as f32 * 0.92 / width;
        let mut left = w as f32 * 0.04;
        for c in board.title.chars() {
            let mut glyph = scaled.scaled_glyph(c);
            glyph.scale.x *= factor;
            glyph.position = point(left, 70. * scale);
            left += advance(c) * factor;
            let Some(shape) = font.outline_glyph(glyph) else {
                continue;
            };
            let bounds = shape.px_bounds();
            shape.draw(|i, j, coverage| {
                let ix = (bounds.min.x + i as f32) as u32;
                let iy = (bounds.min.y + j as f32) as u32;
                if ix < w && iy < h {
                    self.ink(x + ix, y + iy, cinema, coverage);
                }
            });
        }
    }
}
