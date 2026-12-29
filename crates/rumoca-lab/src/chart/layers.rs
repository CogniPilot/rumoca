use crate::deck::instruments::{MapBox, MapDash, MapMovingRunway, MapName, MapRotated, MapRunway};

mod generated {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/chart/generated.rs"));
}

pub use generated::{LAYERS, RADIO_GENRES, STYLE};

pub struct Style {
    pub width: f32,
    pub height: f32,
    pub inset: f32,
    pub marker_size: f32,
    pub position_size: f32,
    pub zoom_steps: i8,
    pub north: &'static str,
    pub runway: u32,
    pub approach: u32,
    pub runway_outline: u32,
    pub runway_pavement: u32,
    pub moving_axis: u32,
    pub approach_opacity: u8,
    pub extension: f32,
    pub water: u32,
    pub position: u32,
    pub spawns: &'static str,
    pub fit: &'static str,
    pub follow: &'static str,
    pub zoom_in: &'static str,
    pub zoom_out: &'static str,
    pub distance: &'static str,
    pub extent: &'static str,
}

#[derive(Clone, Copy, Debug)]
pub struct Landmark {
    pub label: &'static str,
    pub east: f32,
    pub north: f32,
}

impl Landmark {
    pub fn width(self) -> f32 {
        2. * MapName::Input {
            x: 0.,
            y: 0.,
            width: 0.,
            height: 0.,
            marker: STYLE.marker_size,
            letters: self.label.chars().count() as f32,
            index: 0.,
        }
        .project()
        .half
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Runway {
    pub ends: [&'static str; 2],
    pub edges: &'static str,
    pub approach: [&'static str; 2],
    pub pavement: [f64; 5],
    pub inset: [f64; 2],
}

impl Runway {
    pub(super) fn axis(&self, pixels: f32) -> MapRunway::Output {
        let [east, north, angle, length, breadth] = self.pavement.map(|v| v as f32);
        MapRunway::Input {
            east,
            north,
            angle,
            length,
            breadth,
            nearInset: self.inset[0] as f32,
            farInset: self.inset[1] as f32,
            extension: STYLE.extension,
            pixels,
        }
        .project()
    }
}

#[derive(Clone, Copy, Debug)]
pub struct ChartImage {
    pub file: &'static str,
    pub west: f32,
    pub east: f32,
    pub north: f32,
    pub south: f32,
}

pub struct Layer {
    pub backdrops: &'static [ChartImage],
    pub runways: &'static [Runway],
    pub landmarks: &'static [Landmark],
    pub world: &'static str,
    pub file: &'static str,
    pub span: f32,
    pub bathymetry: bool,
    pub west: f32,
    pub east: f32,
    pub north: f32,
    pub south: f32,
}

impl Layer {
    /// First image sets the default fit. Wider surveys only supply pixels.
    pub fn images(&self) -> impl DoubleEndedIterator<Item = ChartImage> + '_ {
        let primary = ChartImage {
            file: self.file,
            west: self.west,
            east: self.east,
            north: self.north,
            south: self.south,
        };
        std::iter::once(primary).chain(self.backdrops.iter().copied())
    }
}

pub fn layer(world: &str) -> Option<&'static Layer> {
    LAYERS.iter().find(|layer| layer.world == world)
}

impl Layer {
    /// Paint chart annotations beneath the instrument's symbols on both hosts.
    pub fn annotate(
        &self,
        canvas: &mut crate::deck::Image,
        center: [f32; 2],
        radius: f32,
        heading: f32,
    ) {
        if !(radius.is_finite() && radius > 0.) {
            return;
        }
        let [w, h] = canvas.size().map(|v| v as f32);
        let map = MovingMap {
            center,
            width: w,
            height: h,
            radius,
            heading,
        };
        let own = map.point(center[0], center[1], [0.; 2]);
        let mut occupied = vec![[own.x, own.y]];
        for strip in self.runways {
            map.strip(canvas, strip, own.pixels, &mut occupied);
        }
        for label in self.landmarks {
            let MapRotated::Output { x, y, .. } = map.point(label.east, label.north, [0.; 2]);
            if x < 0. || x >= w || y < 0. || y >= h {
                continue;
            }
            let half = label.width();
            let x = x.clamp(half, (w - half).max(half));
            if let Some(y) = [-1., 1., -2., 2.]
                .map(|k| y + k * 42.)
                .into_iter()
                .find(|&v| v > 38. && v < h - 52. && free(&occupied, x, v, [half + 25., 38.]))
            {
                canvas.rect(
                    (x - half) as i32,
                    y as i32 - 17,
                    (2. * half) as i32,
                    34,
                    [7, 26, 37, 218],
                );
                canvas.text(x, y, 19., [228, 244, 250, 255], label.label);
                occupied.push([x, y]);
            }
        }
    }
}

struct MovingMap {
    center: [f32; 2],
    width: f32,
    height: f32,
    radius: f32,
    heading: f32,
}

fn opaque(rgb: u32) -> [u8; 4] {
    let [_, r, g, b] = rgb.to_be_bytes();
    [r, g, b, 255]
}

impl MovingMap {
    fn point(&self, east: f32, north: f32, [ux, uy]: [f32; 2]) -> MapRotated::Output {
        MapRotated::Input {
            east,
            north,
            ux,
            uy,
            centerEast: self.center[0],
            centerNorth: self.center[1],
            width: self.width,
            height: self.height,
            radius: self.radius,
            heading: self.heading,
        }
        .project()
    }

    fn strip(
        &self,
        canvas: &mut crate::deck::Image,
        runway: &Runway,
        pixels: f32,
        occupied: &mut Vec<[f32; 2]>,
    ) {
        let axis = runway.axis(pixels);
        let [east, north, ..] = runway.pavement.map(|v| v as f32);
        let point = |e, n| {
            let p = self.point(e, n, [0.; 2]);
            [p.x, p.y]
        };
        let a = point(east, north);
        let b = point(axis.endEast, axis.endNorth);
        let first = self.point(axis.nearEast, axis.nearNorth, [axis.dx, axis.dy]);
        let [dx, dy] = [first.dx, first.dy];
        let near = [first.x, first.y];
        let far = point(axis.farEast, axis.farNorth);
        let ink = MapMovingRunway::Input {
            ax: near[0],
            ay: near[1],
            bx: far[0],
            by: far[1],
            dx,
            dy,
            width: self.width,
            height: self.height,
            stripWidth: axis.width,
        }
        .project();
        canvas.line(a, b, ink.border, opaque(STYLE.runway_outline));
        canvas.line(a, b, ink.pavement, opaque(STYLE.runway_pavement));
        canvas.line(near, far, ink.strip, opaque(STYLE.moving_axis));
        let [_, r, g, b] = STYLE.approach.to_be_bytes();
        let ends = [
            (near, ink.nearX, ink.nearY, ink.showNear),
            (far, ink.farX, ink.farY, ink.showFar),
        ];
        for (i, ([x, y], u, v, visible)) in ends.into_iter().enumerate() {
            for k in (0..axis.reach as usize).step_by(ink.period as usize) {
                let d = MapDash::Input {
                    x,
                    y,
                    dx,
                    dy,
                    farEnd: i as f32,
                    offset: k as f32,
                    dash: ink.dash,
                }
                .project();
                canvas.line(
                    [d.ax, d.ay],
                    [d.bx, d.by],
                    ink.approach,
                    [r, g, b, STYLE.approach_opacity],
                );
            }
            if visible > 0. && free(occupied, u, v, [ink.spaceX, ink.spaceY]) {
                canvas.text(u, v, ink.nameSize, opaque(STYLE.runway), runway.ends[i]);
                occupied.push([u, v]);
            }
        }
    }
}

fn free(labels: &[[f32; 2]], u: f32, v: f32, [dx, dy]: [f32; 2]) -> bool {
    labels.iter().all(|&[a, b]| {
        MapBox::Input {
            u,
            v,
            a,
            b,
            dx,
            dy,
            inclusive: 1.,
        }
        .project()
        .overlap
            == 0.
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn moving_chart_rotates_the_displaced_ends_and_avoids_occupied_names() {
        let runway = Runway {
            pavement: [-50., 20., 0., 100., 8.],
            inset: [5., 10.],
            ends: ["09", "27"],
            edges: "",
            approach: ["", ""],
        };
        let mut map = MovingMap {
            center: [0., 0.],
            width: 320.,
            height: 200.,
            radius: 160.,
            heading: 0.,
        };
        let mut canvas = crate::deck::Image::new([320, 200]);
        let mut occupied = vec![[93., 80.]];
        map.strip(&mut canvas, &runway, 1., &mut occupied);
        assert_eq!(occupied, [[93., 80.], [222., 80.]]);
        let sample = |x: usize, y: usize| {
            let index: usize = 4 * (320 * y + x);
            &canvas.rgba[index..index + 4]
        };
        assert_eq!(sample(160, 80), opaque(STYLE.moving_axis));
        assert_eq!(sample(75, 80), [150, 250, 253, STYLE.approach_opacity]);
        assert_eq!(sample(85, 80), [0; 4]);
        map.heading = std::f32::consts::FRAC_PI_2;
        occupied.clear();
        map.strip(&mut canvas, &runway, 1., &mut occupied);
        assert_eq!(occupied, [[140., 167.], [140., 38.]]);
    }
}
