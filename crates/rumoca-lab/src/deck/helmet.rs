//! Head-relative overlay for a simulated cockpit. The host supplies the camera
//! projection and committed game contacts. All positions are logical pixels.
use super::drawing::{Image, ink, lettering};
use super::panel::{self, HEADREFERENCE as HEAD, SIGHT, VISOR};

use super::instruments::{
    HeadingMark, HelmetContact, HelmetFrame, HelmetMarker, HelmetReference, Horizon, NumberValue,
    ReferenceBox, SightLabel,
};

type Point = [f32; 2];

#[derive(Clone, Copy, Debug)]
pub struct View {
    pub size: Point,
    /// Lower left section reserved for open interface controls, as right and top.
    pub dock: Option<Point>,
    pub heading_deg: f32,
    pub look_deg: f32,
    /// Speed in m/s and height in m above sea level, if available.
    pub flight: Option<[f32; 2]>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
#[repr(u8)]
pub enum Symbol {
    Friendly,
    Other,
    Tracking,
    Locked,
}

impl Symbol {
    pub fn from_code(code: u8) -> Self {
        match code {
            0 => Self::Friendly,
            2 => Self::Tracking,
            3 => Self::Locked,
            _ => Self::Other,
        }
    }
}

/// Observation at presentation time, shared by the native and browser cameras.
#[derive(Clone, Copy, Debug, Default)]
pub struct Observer {
    pub seat: usize,
    pub team: u8,
    pub target: Option<usize>,
    pub lock: f64,
    pub missiles: u8,
    pub armed: bool,
    pub cockpit: bool,
}

pub struct Cue {
    pub symbol: Symbol,
    pub marker: bool,
    pub label: bool,
    pub lift: f32,
}

impl Observer {
    pub fn visible(self, health: u8, finished: bool, [width, height]: Point) -> bool {
        HelmetFrame::Input {
            cockpit: self.cockpit.into(),
            armed: self.armed.into(),
            health: health.into(),
            finished: finished.into(),
            width,
            height,
        }
        .project()
        .visible
            > 0.
    }

    pub fn contact(self, seat: usize, team: u8, health: u8, distance: f64) -> Cue {
        let cue = HelmetContact::Input {
            observer: self.seat as f32,
            ownTeam: self.team.into(),
            target: self.target.map_or(-1., |i| i as f32),
            lock: self.lock as f32,
            missiles: self.missiles.into(),
            armed: self.armed.into(),
            cockpit: self.cockpit.into(),
            seat: seat as f32,
            team: team.into(),
            health: health.into(),
            measured: distance.is_finite().into(),
        }
        .project();
        Cue {
            symbol: Symbol::from_code(cue.symbol as u8),
            marker: cue.marker > 0.,
            label: cue.label > 0.,
            lift: cue.lift,
        }
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Contact {
    /// Homogeneous camera coordinates X, Y, W before perspective division.
    pub clip: [f32; 3],
    pub symbol: Symbol,
    pub distance_m: f32,
}

#[derive(Clone, Copy, Debug)]
pub struct Stroke {
    pub start: Point,
    pub end: Point,
    pub width: f32,
    pub color: u32,
    pub border: u32,
    pub opacity: f32,
    pub edge_width: f32,
    pub edge_opacity: f32,
}

pub const SPEED: &str = VISOR.speed;
pub const ALTITUDE: &str = VISOR.altitude;
pub const CAPACITY: usize = panel::CONTACTS.len();

#[derive(Default)]
pub struct Overlay {
    pub strokes: Vec<Stroke>,
    markers: Vec<Marker>,
    labels: Vec<Label>,
}

impl Overlay {
    pub fn update(&mut self, view: View, contacts: &[Contact]) {
        self.strokes.clear();
        self.markers.clear();
        self.labels.clear();
        let [width, height] = view.size;
        if !(width.is_finite() && height.is_finite() && width > 0. && height > 0.) {
            return;
        }
        reference(&mut self.strokes, view);
        self.markers
            .extend(contacts.iter().filter_map(|c| marker(view, *c)));
        self.markers
            .sort_by_key(|m| std::cmp::Reverse(m.contact.symbol));
        for m in &self.markers {
            caption(&mut self.strokes, view, m, &mut self.labels);
        }
        for m in self.markers.iter().rev() {
            m.draw(&mut self.strokes);
        }
    }

    /// Draw on an existing framebuffer without clearing the outside view.
    pub fn paint(&self, image: &mut Image) {
        self.paint_scaled(image, [1., 1.]);
    }

    /// Project logical coordinates onto the backing surface selected by VisorView.
    pub fn paint_scaled(&self, image: &mut Image, [sx, sy]: Point) {
        let pixel = |[x, y]: Point| [x * sx, y * sy];
        for border in [true, false] {
            for s in &self.strokes {
                let mut color = ink(if border { s.border } else { s.color });
                let (width, opacity) = if border {
                    (s.edge_width, s.edge_opacity)
                } else {
                    (s.width, s.opacity)
                };
                color[3] = (opacity * 255.).round() as u8;
                image.line(pixel(s.start), pixel(s.end), width * sx, color);
            }
        }
    }
}

struct Pen<'a> {
    lines: &'a mut Vec<Stroke>,
    color: u32,
    border: u32,
    width: f32,
    opacity: f32,
}

impl Pen<'_> {
    fn line(&mut self, start: Point, end: Point) {
        let edge = super::instruments::StrokeStyle::Input {
            width: self.width,
            opacity: self.opacity,
            outlineWidth: HEAD.outlineWidth,
            outlineOpacity: HEAD.outlineOpacity,
        }
        .project();
        self.lines.push(Stroke {
            edge_width: edge.edgeWidth,
            edge_opacity: edge.edgeOpacity,
            start,
            end,
            width: self.width,
            color: self.color,
            border: self.border,
            opacity: self.opacity,
        });
    }
    fn path(&mut self, points: &[Point]) {
        for pair in points.windows(2) {
            self.line(pair[0], pair[1]);
        }
    }
    fn text(&mut self, p: Point, size: f32, value: &str) {
        lettering(p, size, value, [0., 1.], |a, b| self.line(a, b));
    }
}

fn reference(lines: &mut Vec<Stroke>, view: View) {
    let Some([speed, alt]) = view.flight else {
        return;
    };
    if ![speed, alt, view.heading_deg, view.look_deg]
        .into_iter()
        .all(f32::is_finite)
    {
        return;
    }
    let [width, height] = view.size;
    let frame = HelmetReference::Input {
        width,
        height,
        look: view.look_deg,
        fadeStart: VISOR.fadeStart,
        fadeEnd: VISOR.fadeEnd,
        span: VISOR.width,
        fraction: HEAD.maxWidthFraction,
        textSize: VISOR.textSize,
        tapeFraction: HEAD.tapeFraction,
        tapeBelow: HEAD.tapeBelow,
        heading: view.heading_deg,
        tapeSpan: HEAD.tapeSpan,
        tickStep: HEAD.tickStep as f32,
        extent: HEAD.tapeExtent as f32,
    }
    .project();
    if frame.opacity <= 0. {
        return;
    }
    let mut pen = Pen {
        lines,
        color: VISOR.color as u32,
        border: HEAD.outline as u32,
        width: HEAD.lineWidth,
        opacity: frame.opacity,
    };
    let (x, y, size) = (frame.x, frame.y, frame.size);
    let r = HEAD.crossRadius;
    pen.line([x - r, y], [x + r, y]);
    pen.line([x, y - r], [x, y + r]);
    for (side, reading, factor, divisor) in [
        (-1., speed, HEAD.speedFactor, HEAD.speedDivisor),
        (1., alt, 1., HEAD.altitudeDivisor),
    ] {
        let v = NumberValue::Input {
            reading,
            factor,
            divisor,
            period: 0.,
            unsigned: 0.,
        }
        .project()
        .value;
        let t = format!("{v:.0}");
        let ReferenceBox::Output { center: cx, dx, dy } = ReferenceBox::Input {
            x,
            side,
            stripWidth: frame.stripWidth,
            size,
            characters: t.len() as f32,
        }
        .project();
        pen.path(&[
            [cx - dx, y - dy],
            [cx + dx, y - dy],
            [cx + dx, y + dy],
            [cx - dx, y + dy],
            [cx - dx, y - dy],
        ]);
        pen.text([cx, y], size, &t);
    }
    heading(&mut pen, &frame);
}

fn heading(pen: &mut Pen<'_>, frame: &HelmetReference::Output) {
    let (x, y, size) = (frame.x, frame.tapeY, frame.size);
    let step = HEAD.tickStep as f32;
    let h = HEAD.majorHeight;
    for m in (frame.first as i32..=frame.last as i32).step_by(HEAD.tickStep as usize) {
        let mark = HeadingMark::Input {
            heading: frame.bearing,
            step,
            spacing: frame.spacing,
            center: x,
            index: m as f32 / step - frame.nearest,
            majorStep: HEAD.majorStep as f32,
            majorHeight: h,
            minorHeight: h / 2.,
        }
        .project();
        pen.line([mark.x, y], [mark.x, y + mark.tick]);
        if mark.major > 0. {
            pen.text(
                [mark.x, y - size * 0.75],
                size,
                &format!("{:02}", mark.label as i32),
            );
        }
    }
    pen.path(&[
        [x - h / 2., y + 1.6 * h],
        [x, y + h],
        [x + h / 2., y + 1.6 * h],
    ]);
    pen.text(
        [x, y + h * 1.7 + size * 0.7],
        size,
        &format!("{:03}", frame.current as i32),
    );
}

struct Marker {
    contact: Contact,
    center: Point,
    arrow: Option<f32>,
}

fn marker(view: View, contact: Contact) -> Option<Marker> {
    if !contact.clip.iter().all(|n| n.is_finite())
        || !contact.distance_m.is_finite()
        || contact.distance_m < 0.
    {
        return None;
    }
    let [width, height] = view.size;
    let [right, top] = view.dock.unwrap_or_default();
    let m = HelmetMarker::Input {
        clipX: contact.clip[0],
        clipY: contact.clip[1],
        clipW: contact.clip[2],
        width,
        height,
        inset: panel::MARKERSIZE as f32 * SIGHT.edgeInset,
        friendly: (contact.symbol == Symbol::Friendly).into(),
        dock: view.dock.is_some().into(),
        right,
        top,
    }
    .project();
    (m.visible > 0.).then_some(Marker {
        contact,
        center: [m.x, m.y],
        arrow: (m.arrow > 0.).then_some(m.angle),
    })
}

impl Marker {
    fn radius(&self) -> f32 {
        panel::MARKERSIZE as f32
            * if self.contact.symbol >= Symbol::Tracking {
                SIGHT.selectedRadius
            } else {
                SIGHT.otherRadius
            }
    }
    fn ink<'a>(&self, lines: &'a mut Vec<Stroke>) -> Pen<'a> {
        let color = match self.contact.symbol {
            Symbol::Friendly => panel::FRIENDLY,
            Symbol::Other => panel::CONTACTCOLOR,
            Symbol::Tracking => panel::TRACKCOLOR,
            Symbol::Locked => panel::LOCKCOLOR,
        };
        Pen {
            lines,
            color,
            border: SIGHT.outline as u32,
            width: SIGHT.lineWidth,
            opacity: 1.,
        }
    }
    fn draw(&self, lines: &mut Vec<Stroke>) {
        let mut pen = self.ink(lines);
        let [x, y] = self.center;
        let r = self.radius();
        if self.contact.symbol >= Symbol::Tracking {
            pen.width = SIGHT.selectedWidth;
        }
        if let Some(angle) = self.arrow {
            let plane = Horizon {
                origin: [x, y],
                bank: -angle,
                aspect: 1.,
            };
            let l = SIGHT.pointerLength / 2.;
            let h = SIGHT.pointerHeight / 2.;
            let rotate = |u, v| plane.point(u, v);
            pen.path(&[rotate(-l, -h), rotate(l, 0.), rotate(-l, h)]);
        } else if self.contact.symbol >= Symbol::Tracking {
            for a in [-r, r] {
                for b in [-r, r] {
                    pen.path(&[
                        [x + a, y + b * SIGHT.corner],
                        [x + a, y + b],
                        [x + a * SIGHT.corner, y + b],
                    ]);
                }
                pen.line([x + a, y], [x + a * SIGHT.arm, y]);
                pen.line([x, y + a], [x, y + a * SIGHT.arm]);
            }
            if self.contact.symbol == Symbol::Locked {
                let circle = |i| {
                    let (s, c) = (std::f32::consts::TAU * (i as f32 / 32.)).sin_cos();
                    [x + r * SIGHT.ring * c, y + r * SIGHT.ring * s]
                };
                for i in 0..32 {
                    pen.line(circle(i), circle(i + 1));
                }
            }
        } else if self.contact.symbol == Symbol::Other {
            pen.path(&[[x, y - r], [x + r, y], [x, y + r], [x - r, y], [x, y - r]]);
        } else {
            pen.path(&[[x - r, y], [x, y - r * 0.65], [x + r, y]]);
        }
    }
}

struct Label {
    x: f32,
    y: f32,
    half: f32,
}
fn caption(lines: &mut Vec<Stroke>, view: View, m: &Marker, used: &mut Vec<Label>) {
    let d = m.contact.distance_m;
    let range = match panel::RANGE_UNIT {
        "NM" => format!("{:.2} NM", d / 1852.),
        _ if d < 1000. => format!("{d:.0} M"),
        _ => format!("{:.2} KM", d / 1000.),
    };
    let label = if m.contact.symbol == Symbol::Locked {
        format!("{}  {range}", SIGHT.lockCaption)
    } else {
        range
    };
    let size = panel::RANGESIZE as f32;
    let [width, height] = view.size;
    let [right, top] = view.dock.unwrap_or_default();
    for i in 0..6 {
        let slot = SightLabel::Input {
            x: m.center[0],
            y: m.center[1],
            width,
            height,
            radius: m.radius(),
            size,
            characters: label.len() as f32,
            index: i as f32,
            dock: view.dock.is_some().into(),
            right,
            top,
        }
        .project();
        if slot.valid <= 0. {
            continue;
        }
        let (x, y, half, stride) = (slot.px, slot.py, slot.halfWidth, slot.stride);
        if used
            .iter()
            .any(|l| (x - l.x).abs() < half + l.half && (y - l.y).abs() < stride)
        {
            continue;
        }
        used.push(Label { x, y, half });
        let mut pen = m.ink(lines);
        pen.width = (size * 0.116).max(1.25);
        pen.text([x, y], size, &label);
        break;
    }
}

#[cfg(test)]
mod tests;
