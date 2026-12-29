//! Antialiased display primitives in pixel coordinates and sRGB colours.
pub type Color = [u8; 4];
use super::panel::PALETTE;
pub const GREEN: Color = ink(PALETTE.normal as u32);
pub const WHITE: Color = ink(PALETTE.bright as u32);
pub const DARK: Color = ink(PALETTE.dim as u32);
pub const CYAN: Color = ink(PALETTE.accent as u32);
pub const AMBER: Color = ink(PALETTE.caution as u32);
pub const CLEAR: Color = [0; 4];

pub(super) const fn ink(rgb: u32) -> Color {
    let [_, r, g, b] = rgb.to_be_bytes();
    [r, g, b, 255]
}

pub(super) struct Annunciator {
    pub signal: &'static str,
    pub threshold: f32,
    pub caption: &'static str,
    pub x: f32,
    pub y: f32,
    pub width: f32,
    pub height: f32,
    pub size: f32,
}

impl Annunciator {
    pub(super) fn active(&self, read: &super::Reader<'_>) -> bool {
        read(self.signal) > self.threshold
    }

    pub(super) fn draw(&self, image: &mut Image, read: &super::Reader<'_>) {
        if self.active(read) {
            let (x, y) = (self.x - self.width * 0.5, self.y - self.height * 0.5);
            let color = super::panel::HUD_INK;
            image.rect(
                x as i32,
                y as i32,
                self.width as i32,
                self.height as i32,
                [8, 14, 11, 152],
            );
            image.frame(x, y, self.width, self.height, color);
            image.text(self.x, self.y, self.size, color, self.caption);
        }
    }
}

/// GPU vertex instance. Rectangles use a zero width and two opposite corners.
/// Keep the clip with the operation so whole instruments can use one draw.
fn mark(points: [f32; 4], clip: [f32; 4], width: f32, rgba: Color) -> [u8; 40] {
    let mut bytes = [0; 40];
    bytes[..16].copy_from_slice(points.map(f32::to_le_bytes).as_flattened());
    bytes[16..32].copy_from_slice(clip.map(f32::to_le_bytes).as_flattened());
    bytes[32..36].copy_from_slice(&width.to_le_bytes());
    bytes[36..].copy_from_slice(&rgba);
    bytes
}

pub struct Image {
    marks: Option<Vec<[u8; 40]>>,
    width: usize,
    height: usize,
    pub rgba: Vec<u8>,
    pub clip: [i32; 4],
}
impl Image {
    pub fn new([width, height]: [usize; 2]) -> Self {
        Self {
            width,
            height,
            marks: None,
            rgba: vec![0; width * height * 4],
            clip: [0, 0, width as i32, height as i32],
        }
    }
    /// Record the very same layout as the software canvas for GPU rasterization.
    pub fn display_list(size: [usize; 2]) -> Self {
        let mut canvas = Self::new([0, 0]);
        [canvas.width, canvas.height] = size;
        canvas.marks = Some(Vec::new());
        canvas.clear(CLEAR);
        canvas
    }
    pub fn display_data(&self) -> &[u8] {
        self.marks
            .as_deref()
            .expect("expected a display list")
            .as_flattened()
    }
    pub fn display_bytes(&self) -> (*const u8, usize) {
        let data = self.display_data();
        (data.as_ptr(), data.len())
    }
    pub fn size(&self) -> [usize; 2] {
        [self.width, self.height]
    }
    pub fn clear(&mut self, color: Color) {
        self.clip = [0, 0, self.width as i32, self.height as i32];
        if let Some(marks) = &mut self.marks {
            marks.clear();
            if color == CLEAR {
                return;
            }
        }
        if color == CLEAR {
            self.rgba.fill(0);
        } else {
            self.rect(0, 0, self.width as i32, self.height as i32, color);
        }
    }
    pub fn rect(&mut self, x: i32, y: i32, w: i32, h: i32, color: Color) {
        let x0 = x.max(self.clip[0]);
        let x1 = (x + w).min(self.clip[2]);
        if x0 >= x1 {
            return;
        }
        if let Some(marks) = &mut self.marks {
            let rect = [x0, y.max(self.clip[1]), x1, (y + h).min(self.clip[3])];
            if rect[1] < rect[3] {
                let points = rect.map(|n| n as f32);
                marks.push(mark(points, points, 0., color));
            }
            return;
        }
        for row in y.max(self.clip[1])..(y + h).min(self.clip[3]) {
            let offset = row as usize * self.width;
            for dst in self.rgba[4 * (offset + x0 as usize)..4 * (offset + x1 as usize)]
                .chunks_exact_mut(4)
            {
                dst.copy_from_slice(&color);
            }
        }
    }
    fn dot(&mut self, x: i32, y: i32, color: Color, coverage: f32) {
        let i = (self.width * y as usize + x as usize) * 4;
        let a = (coverage.min(1.) * f32::from(color[3])) as u8;
        if a == 255 || self.rgba[i + 3] == 0 {
            self.rgba[i..i + 3].copy_from_slice(&color[..3]);
            self.rgba[i + 3] = a;
        } else {
            let back = u32::from(self.rgba[i + 3]) * (255 - u32::from(a)) / 255;
            let alpha = u32::from(a) + back;
            for (dst, &ink) in self.rgba[i..i + 3].iter_mut().zip(&color) {
                *dst = ((u32::from(*dst) * back + u32::from(ink) * u32::from(a)) / alpha) as u8;
            }
            self.rgba[i + 3] = alpha as u8;
        }
    }
    pub fn line(&mut self, [ax, ay]: [f32; 2], [bx, by]: [f32; 2], width: f32, color: Color) {
        if let Some(marks) = &mut self.marks {
            marks.push(mark(
                [ax, ay, bx, by],
                self.clip.map(|n| n as f32),
                width,
                color,
            ));
            return;
        }
        let dx = bx - ax;
        let dy = by - ay;
        let inv = 1. / (dx * dx + dy * dy).max(0.0001);
        let r = 0.5 * (width + 1.);
        let x0 = ((ax.min(bx) - r).floor() as i32).max(self.clip[0]);
        let x1 = ((ax.max(bx) + r).ceil() as i32).min(self.clip[2]);
        let y0 = ((ay.min(by) - r).floor() as i32).max(self.clip[1]);
        let y1 = ((ay.max(by) + r).ceil() as i32).min(self.clip[3]);
        for y in y0..y1 {
            let py = y as f32 + 0.5 - ay;
            for x in x0..x1 {
                let px = x as f32 + 0.5 - ax;
                let t = ((px * dx + py * dy) * inv).clamp(0., 1.);
                let d = (px - t * dx).powi(2) + (py - t * dy).powi(2);
                if d < r * r {
                    self.dot(x, y, color, r - d.sqrt());
                }
            }
        }
    }
    pub fn circle(&mut self, x: f32, y: f32, r: f32, width: f32, color: Color) {
        let n = (r * 1.5).clamp(24., 128.) as usize;
        let mut prev = [x + r, y];
        for i in 1..=n {
            let (s, c) = (std::f32::consts::TAU * i as f32 / n as f32).sin_cos();
            let next = [x + c * r, y + s * r];
            self.line(prev, next, width, color);
            prev = next;
        }
    }
    pub fn frame(&mut self, x: f32, y: f32, w: f32, h: f32, color: Color) {
        let corners = [[x, y], [x + w, y], [x + w, y + h], [x, y + h], [x, y]];
        for seg in corners.windows(2) {
            self.line(seg[0], seg[1], 2., color);
        }
    }
    pub fn text(&mut self, x: f32, y: f32, h: f32, color: Color, text: &str) {
        self.rotated([x, y], h, color, text, [0., 1.]);
    }
    pub fn rotated(
        &mut self,
        [x, y]: [f32; 2],
        h: f32,
        color: Color,
        text: &str,
        [s, c]: [f32; 2],
    ) {
        lettering([x, y], h, text, [s, c], |a, b| {
            self.line(a, b, (h * 0.108).max(1.5), color)
        });
    }
}

pub(super) fn lettering(
    [x, y]: [f32; 2],
    h: f32,
    text: &str,
    [s, c]: [f32; 2],
    mut line: impl FnMut([f32; 2], [f32; 2]),
) {
    let step = h / 6.;
    let mut left = -(text.len() as f32 * 2.94 - 0.94);
    for ch in text.bytes() {
        let mut last = None;
        for v in strokes(ch).bytes() {
            if v == b' ' {
                last = None;
                continue;
            }
            let i = if v >= b'A' { v - b'A' + 10 } else { v - b'0' };
            let px = (left + f32::from(i % 5)) * step * 0.81;
            let py = (f32::from(i / 5) - 3.) * step;
            let point = [x + c * px - s * py, y + s * px + c * py];
            if let Some(start) = last {
                line(start, point);
            }
            last = Some(point);
        }
        left += 5.88;
    }
}

// Paths through the five by seven grid of a monoline avionics character cell.
fn strokes(ch: u8) -> &'static str {
    match ch {
        b'0' => "15PVXT931 P9",
        b'1' => "62W UY",
        b'2' => "5139EPUY",
        b'3' => "5139EHIOTXVP",
        b'4' => "X3FJ",
        b'5' => "40FIOTXVP",
        b'6' => "9315PVXTOIF",
        b'7' => "04V",
        b'8' => "15AFIE931 FIOTXVPKF",
        b'9' => "JFA5139TXVP",
        b'A' => "U5139Y FJ",
        b'B' => "U039EIF IOTXU FI",
        b'C' => "9315PVXT",
        b'D' => "U039TXU",
        b'E' => "40UY FI",
        b'F' => "U04 FI",
        b'G' => "9315PVXTJH",
        b'H' => "0U 4Y FJ",
        b'I' => "04 2W UY",
        b'J' => "04 3SWVP",
        b'K' => "0U 4FY",
        b'L' => "0UY",
        b'M' => "U0H4Y",
        b'N' => "U0Y4",
        b'O' => "15PVXT931",
        b'P' => "U039EIF",
        b'Q' => "15PVXT931 MY",
        b'R' => "U039EIF HY",
        b'S' => "9315AFIOTXVP",
        b'T' => "04 2W",
        b'U' => "0PVXT4",
        b'V' => "0KW O4 OW",
        b'W' => "0UHY4",
        b'X' => "0Y 4U",
        b'Y' => "0H4 HW",
        b'Z' => "04UY",
        b'-' => "FJ",
        b'a' => "BDJYVPKO",
        b'm' => "UAFBCHW HDEY",
        b's' => "EBFKNTXU",
        b'+' => "FJ 7R",
        b'/' => "U4",
        b'.' => "WW",
        b':' => "77 RR",
        b'%' => "55 TT U4",
        b'=' => "AE KO",
        b'<' => "3FX",
        b'>' => "1JV",
        b'?' => "5139EHM WW",
        b'_' => "UY",
        b'[' => "30UX",
        b']' => "14YV",
        b'*' => "FJ 6S 8Q",
        _ => "",
    }
}
