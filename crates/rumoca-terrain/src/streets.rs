//! Street sections, pavement and markings for both streaming and baked surveys.
pub(crate) mod amenities;
pub(crate) mod decks;
pub(crate) mod drape;
pub(crate) mod markings;
pub(crate) mod page;
pub(crate) mod pavement;
mod steps;
pub(crate) mod supports;
mod walks;

pub(crate) use drape::Layer;
use drape::Material;
use glam::Vec2;
pub(crate) use pavement::Pavement as Mesh;
use serde::Deserialize;
use std::collections::BTreeMap;
pub(crate) trait Elevation {
    fn at(&self, x: f32, z: f32) -> f32;

    fn owns(&self, _face: [glam::Vec3; 3]) -> bool {
        true
    }
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Deck {
    #[cfg(terrain_survey)]
    pub(crate) half_width: f32,
    #[cfg(terrain_survey)]
    pub(crate) lanes: usize,
    #[cfg(terrain_survey)]
    pub(crate) direction: Option<String>,
    #[cfg(terrain_survey)]
    pub(crate) centerline: Vec<[f64; 3]>,
    pub(crate) profile: Vec<(f64, Option<f32>)>,
    #[serde(default)]
    pub(crate) fill_ranges: Vec<[f64; 2]>,
}

#[derive(Clone, Copy, PartialEq)]
pub(crate) enum Kind {
    Motorway,
    Main,
    Residential,
    Alley,
    Ramp,
}

impl Kind {
    // Stable StreetProfile class codes, independent of Rust declaration order.
    pub(crate) fn profile_code(self) -> f64 {
        match self {
            Self::Motorway => 0.,
            Self::Main => 1.,
            Self::Residential => 2.,
            Self::Alley => 3.,
            Self::Ramp => 4.,
        }
    }
}

impl Kind {
    #[cfg(terrain_survey)]
    pub(crate) fn from_class(class: &str) -> Option<Self> {
        Some(match class {
            "A" | "S1100" => Self::Motorway,
            "B" | "C" | "S1200" => Self::Main,
            "D" | "S1400" => Self::Residential,
            "E" | "S1730" => Self::Alley,
            "F" | "S1630" => Self::Ramp,
            _ => return None,
        })
    }
}

#[derive(Clone, Copy)]
pub(crate) struct Roadway {
    pub(crate) oneway: bool,
    pub(crate) lanes: usize,
    pub(crate) bridge: bool,
    pub(crate) level: i32,
    pub(crate) id: usize,
    pub(crate) kind: Kind,
    pub(crate) width: f32,
}

#[derive(Clone, Copy)]
pub(crate) struct Station {
    pub(crate) p: Vec2,
    pub(crate) normal: Vec2,
    pub(crate) ground: f32,
    pub(crate) fill: bool,
    // Absolute height at the deck centerline. Sample actual cross-slope elsewhere.
    pub(crate) grade: Option<f32>,
}

impl Station {
    pub(crate) fn height(self) -> f32 {
        self.grade.unwrap_or(self.ground)
    }
}

#[derive(Clone, Copy)]
pub(crate) struct Span {
    pub(crate) road: Roadway,
    pub(crate) a: Station,
    pub(crate) b: Station,
    pub(crate) distance: f32,
}

pub(crate) fn profile(heights: &[(f64, Option<f32>)], s: f64, ground: f32) -> Option<f32> {
    let &[(a, ha), (b, hb)] = heights
        .array_windows()
        .find(|[(a, _), (b, _)]| *a <= s && s <= *b)?;
    let t = ((s - a) / (b - a)) as f32;
    Some(ha.unwrap_or(ground) * (1. - t) + hb.unwrap_or(ground) * t)
}

pub(crate) fn join(a: Vec2, b: Vec2) -> Vec2 {
    let normal = (a + b).normalize_or_zero().perp();
    normal / normal.dot(b.perp()).max(0.7)
}

pub(crate) fn subdivide(
    road: Roadway,
    points: &[(Vec2, f64)],
    deck: Option<&Deck>,
    grid: &dyn Elevation,
    limit: f32,
    spans: &mut Vec<Span>,
) {
    let mut distance = 0.;
    for (i, &[(p, s), (q, t)]) in points.array_windows().enumerate() {
        let d = q - p;
        let len = d.length();
        if len < 0.01 {
            continue;
        }
        let dir = d / len;
        let prev = if i == 0 {
            dir
        } else {
            (p - points[i - 1].0).normalize_or_zero()
        };
        let next = points
            .get(i + 2)
            .map_or(dir, |r| (r.0 - q).normalize_or_zero());
        let (left, right) = (join(prev, dir), join(dir, next));
        let at = |u: f32| {
            let p = p + d * u;
            let ground = grid.at(p.x, -p.y);
            let station = s + (t - s) * f64::from(u);
            let grade = deck.and_then(|d| profile(&d.profile, station, ground));
            let fill = deck.is_some_and(|d| {
                d.fill_ranges
                    .iter()
                    .any(|&[a, b]| (a..=b).contains(&station))
            });
            Station {
                p,
                normal: left.lerp(right, u),
                ground,
                fill,
                grade,
            }
        };
        let steps = (len / 3.5).ceil() as usize;
        let mut a = at(0.);
        for j in 1..=steps {
            let b = at(j as f32 / steps as f32);
            if a.p.midpoint(b.p).abs().max_element() < limit {
                spans.push(Span {
                    road,
                    a,
                    b,
                    distance,
                });
            }
            distance += len / steps as f32;
            a = b;
        }
    }
}

pub(crate) type Cell = (i32, i32);
pub(crate) fn cell(p: Vec2) -> Cell {
    ((p.x / 20.).floor() as i32, (p.y / 20.).floor() as i32)
}

// Individual spans are at most 3.5 m. One ring of buckets also covers the
// widest interstate half width and the walk on the intersecting street.
pub(crate) struct Crossings<'a>(BTreeMap<Cell, Vec<&'a Span>>, walks::Layout);
impl<'a> Crossings<'a> {
    pub(crate) fn new(spans: &'a [Span]) -> Self {
        let mut cells: BTreeMap<Cell, Vec<&Span>> = BTreeMap::new();
        for span in spans {
            cells
                .entry(cell(span.a.p.midpoint(span.b.p)))
                .or_default()
                .push(span);
        }
        Self(cells, walks::Layout::default())
    }

    pub(crate) fn blocked(&self, span: &Span, p: Vec2, z: f32) -> bool {
        self.near(p, |other| span.obstructs(other, p, z))
    }

    pub(crate) fn near(&self, p: Vec2, hit: impl Fn(&Span) -> bool) -> bool {
        self.at(p).any(hit)
    }

    pub(crate) fn at(&self, p: Vec2) -> impl Iterator<Item = &'a Span> + '_ {
        let (x, y) = cell(p);
        (x - 1..=x + 1)
            .flat_map(move |i| (y - 1..=y + 1).map(move |j| (i, j)))
            .filter_map(|cell| self.0.get(&cell))
            .flatten()
            .copied()
    }
}

pub(crate) type Rgb = [f32; 3];
pub(crate) type Line = [[f32; 3]; 2];
pub(crate) const ASPHALT: Rgb = [0.096, 0.099, 0.104];
pub(crate) const EDGE: Rgb = [0.67, 0.66, 0.59];
pub(crate) const YELLOW: Rgb = [0.91, 0.53, 0.05];
const CURB: Rgb = [0.38, 0.36, 0.32];
pub(crate) const SLAB: Rgb = [0.28, 0.27, 0.25];

pub(crate) struct Dimensions {
    pub(crate) pavement_height: f32,
    pub(crate) curb_height: f32,
    pub(crate) curb_width: f32,
    pub(crate) walk_width: f32,
    slab_depth: f32,
    parapet_width: f32,
    parapet_height: f32,
    ramp_lip: f32,
}

pub(crate) fn dimensions() -> &'static Dimensions {
    use std::sync::OnceLock;
    static SHAPE: OnceLock<Dimensions> = OnceLock::new();
    SHAPE.get_or_init(|| {
        let [
            pavement_height,
            curb_height,
            curb_width,
            walk_width,
            slab_depth,
            parapet_width,
            parapet_height,
            ramp_lip,
        ] = crate::rules::street_dimensions::evaluate([]).map(|n| n as f32);
        Dimensions {
            pavement_height,
            curb_height,
            curb_width,
            walk_width,
            slab_depth,
            parapet_width,
            parapet_height,
            ramp_lip,
        }
    })
}

fn strip(mesh: &mut Layer, color: Rgb, low: Line, high: Line) {
    mesh.band(Material::Plain, color, low, high);
}

fn raised(line: Line, h: f32) -> Line {
    line.map(|[x, y, z]| [x, y, z + h])
}

fn between(a: Line, b: Line, t: f32) -> Line {
    std::array::from_fn(|i| {
        glam::Vec3::from_array(a[i])
            .lerp(glam::Vec3::from_array(b[i]), t)
            .to_array()
    })
}

fn section(line: Line, from: f32, to: f32) -> Line {
    let [a, b] = line.map(glam::Vec3::from_array);
    [from, to].map(|t| a.lerp(b, t).to_array())
}

fn crosswalk(
    mesh: &mut Layer,
    [lo, hi]: [Line; 2],
    width: f32,
    approach: f32,
    side: f32,
    [start, end]: [f32; 2],
) {
    let bars = (width / 0.88).round() as usize;
    let paint = |t| raised(between(lo, hi, t), 0.028);
    for i in 0..bars {
        let bar = |f| section(paint((i as f32 + f) / bars as f32), start, end);
        strip(mesh, EDGE, bar(0.22_f32), bar(0.78_f32));
    }
    if side == approach {
        let (a, b) = if side > 0. {
            (0.88, 0.99)
        } else {
            (0.01, 0.12)
        };
        strip(
            mesh,
            EDGE,
            section(paint(0.04), a, b),
            section(paint(0.96), a, b),
        );
    }
}

impl Span {
    pub(crate) fn draped(&self) -> bool {
        self.a.grade.is_none() && self.b.grade.is_none()
    }
    pub(crate) fn obstructs(&self, other: &Span, p: Vec2, z: f32) -> bool {
        self.intersects(other, p, z, 1.8)
    }

    pub(crate) fn intersects(&self, other: &Span, p: Vec2, z: f32, pad: f32) -> bool {
        if self.road.id == other.road.id {
            return false;
        }
        let d = other.b.p - other.a.p;
        let t = ((p - other.a.p).dot(d) / d.length_squared()).clamp(0., 1.);
        let q = other.a.p + t * d;
        if q.distance_squared(p) > (other.road.width + pad).powi(2) {
            return false;
        }
        let h = other.a.height() + t * (other.b.height() - other.a.height());
        (z - h).abs() < 2.5
    }

    pub(crate) fn line(&self, grid: &dyn Elevation, offset: f32) -> Line {
        [self.a, self.b].map(|station| {
            let p = station.p + station.normal * offset;
            let z = if self.draped() {
                0.
            } else {
                station.grade.unwrap_or_else(|| grid.at(p.x, -p.y))
            };
            [p.x, p.y, z + dimensions().pavement_height]
        })
    }

    fn deck(&self, grid: &dyn Elevation, mesh: &mut Layer, side: f32, walk: bool, rail: bool) {
        let dims = dimensions();
        let width = self.road.width + if walk { dims.walk_width } else { 0. };
        let edge = self.line(grid, width * side);
        let outside = self.line(grid, (width + dims.parapet_width) * side);
        let bottom = raised(outside, -dims.slab_depth);
        let mut band = |color, a, b| {
            if side > 0. {
                strip(mesh, color, a, b)
            } else {
                strip(mesh, color, b, a)
            }
        };
        // Parapets sit outside the walking surface and line the deck fascia.
        let fascia = if rail { dims.parapet_height } else { 0. };
        if rail {
            band(
                CURB,
                raised(edge, if walk { dims.curb_height } else { 0. }),
                raised(edge, fascia),
            );
        }
        band(EDGE, raised(edge, fascia), raised(outside, fascia));
        band(SLAB, raised(outside, fascia), bottom);
        band(
            [0.18, 0.17, 0.16],
            bottom,
            raised(self.line(grid, 0.), -dims.slab_depth),
        );
    }

    pub(crate) fn draw(
        &self,
        grid: &dyn Elevation,
        crossings: &Crossings,
        mesh: &mut Layer,
        station: f32,
    ) {
        let w = self.road.width;
        let center = self.line(grid, 0.);
        let mid = self.a.p.midpoint(self.b.p);
        let height = (self.a.height() + self.b.height()) * 0.5;
        let crossing = crossings
            .1
            .stripe(self)
            .map(|range| (0., range))
            .or_else(|| crossings.approach(self).map(|side| (side, [0.18, 0.82])));
        let junction = crossings.blocked(self, mid, height);
        let elevated = !self.draped() && decks::raised(self);
        for side in [-1., 1.] {
            let edge = self.line(grid, w * side);
            let (lo, hi) = if side > 0. {
                (center, edge)
            } else {
                (edge, center)
            };
            mesh.band(Material::Asphalt, ASPHALT, lo, hi);
            let walk = crossings.1.sidewalk(self.road, side)
                && (!elevated || decks::clear(self, crossings, side, w + dimensions().walk_width));
            if walk {
                let mut draw =
                    |range| self.sidewalk(grid, mesh, side, range, crossing.map(|(_, r)| r));
                if elevated {
                    draw([0., 1.])
                } else {
                    walks::sections(self, crossings, side, draw)
                }
            }
            if elevated {
                let rail = walk || decks::clear(self, crossings, side, w);
                self.deck(grid, mesh, side, walk, rail);
            }
            if let Some((incoming, range)) = crossing {
                crosswalk(mesh, [lo, hi], w, incoming, side, range);
                continue;
            }
            markings::draw(self, crossings, mesh, [lo, hi], side, junction, station);
        }
    }

    fn sidewalk(
        &self,
        grid: &dyn Elevation,
        mesh: &mut Layer,
        side: f32,
        [a, b]: [f32; 2],
        ramp: Option<[f32; 2]>,
    ) {
        let w = self.road.width;
        let dims = dimensions();
        let line = |distance| section(self.line(grid, distance * side), a, b);
        let edge = line(w);
        let ramp = ramp.filter(|&[start, end]| start < b && end > a);
        let lip = if ramp.is_some() {
            dims.ramp_lip
        } else {
            dims.curb_height
        };
        let curb = raised(edge, lip);
        let inner = raised(line(w + dims.curb_width), lip);
        let base = line(w + dims.walk_width);
        let outer = raised(base, dims.curb_height);
        if side > 0. {
            mesh.band(Material::Concrete, SLAB, inner, outer);
        } else {
            mesh.band(Material::Concrete, SLAB, outer, inner);
        }
        let mut band = |color, a, b| {
            if side > 0. {
                strip(mesh, color, a, b)
            } else {
                strip(mesh, color, b, a)
            }
        };
        band(CURB, edge, curb);
        band(CURB, curb, inner);
        band(CURB, outer, raised(base, -0.15));
        if let Some(range) = ramp {
            let [start, end] = range.map(|f| ((f - a) / (b - a)).clamp(0., 1.));
            let pad = |t| raised(section(between(inner, outer, t), start, end), 0.012);
            band([0.81, 0.43, 0.055], pad(0.), pad(0.35));
            for row in 0..4 {
                let t = (row as f32 + 0.4) * 0.08;
                band(
                    [0.98, 0.62, 0.1],
                    raised(pad(t), 0.008),
                    raised(pad(t + 0.018), 0.008),
                );
            }
        }
    }
}
