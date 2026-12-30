//! Estimated bridge supports for the visual mesh. No change to the deck profile.
use super::{Crossings, Elevation, Mesh, Rgb, Span, dimensions};
use crate::rules::street_support;
use glam::Vec2;

const BEAM: Rgb = [0.24, 0.23, 0.205];
const SHAFT: Rgb = [0.35, 0.335, 0.305];

fn profile(s: &Span, end: bool, previous: f32, remaining: f32) -> [f32; 19] {
    street_support::evaluate([
        s.road.kind.profile_code(),
        s.road.width.into(),
        dimensions().walk_width.into(),
        s.a.grade.is_some().into(),
        s.a.fill.into(),
        s.a.height().into(),
        s.a.ground.into(),
        dimensions().pavement_height.into(),
        end.into(),
        previous.into(),
        remaining.into(),
    ])
    .map(|x| x as f32)
}

// Check the full transverse support, including its end caps. Unlike surface
// intersections, a road crossing several metres below must block placement.
fn clear(span: &Span, crossings: &Crossings) -> bool {
    let [half, ..] = profile(span, false, 0., 0.);
    let n = half.ceil() as i32;
    let step = span.a.normal.normalize() * (half / n as f32);
    (-n..=n).all(|i| {
        let p = span.a.p + step * i as f32;
        !crossings.near(p, |other| {
            if other.road.id == span.road.id {
                return false;
            }
            let axis = other.b.p - other.a.p;
            let t = ((p - other.a.p).dot(axis) / axis.length_squared()).clamp(0., 1.);
            let [_, keep_out, ..] = profile(other, false, 0., 0.);
            p.distance_squared(other.a.p + axis * t) < keep_out.powi(2)
        })
    })
}

fn elevated(s: &Span) -> bool {
    if s.a.grade.is_none() {
        return false;
    }
    let [_, _, raised, ..] = profile(s, false, 0., 0.);
    raised > 0.
}

fn stations<'a>(deck: &'a [Span], crossings: &Crossings) -> Vec<&'a Span> {
    let mut clear = deck.iter().filter(|s| clear(s, crossings));
    let Some(first) = clear.next() else {
        return vec![];
    };
    let mut chosen = vec![first];
    let Some(last) = clear.next_back() else {
        return chosen;
    };
    let mut prev = first.distance;
    for span in clear {
        let [_, _, _, select, ..] = profile(
            span,
            false,
            span.distance - prev,
            last.distance - span.distance,
        );
        if select > 0. {
            chosen.push(span);
            prev = span.distance;
        }
    }
    let [_, _, _, _, finish, ..] = profile(last, true, last.distance - prev, 0.);
    if finish > 0. {
        chosen.push(last);
    }
    chosen
}

pub(crate) fn draw(mesh: &mut Mesh, spans: &[Span], crossings: &Crossings, grid: &dyn Elevation) {
    let connected = |a: &Span, b: &Span| {
        a.road.id == b.road.id
            && a.b.p.distance_squared(b.a.p) < 0.001
            && elevated(a) == elevated(b)
    };
    for deck in spans
        .chunk_by(connected)
        .filter(|d| d.len() >= 2 && elevated(&d[0]))
    {
        let chosen = stations(deck, crossings);
        for (i, s) in chosen.iter().enumerate() {
            // Decide ownership after spacing and clearance. The shafts, pads and
            // beam belong to one page even where the frame straddles its edge.
            if !grid.owns([s.a.p.extend(s.a.height()); 3]) {
                continue;
            }
            let end = i == 0 || i + 1 == chosen.len();
            Frame {
                grid,
                across: s.a.normal.normalize(),
                center: s.a.p,
            }
            .draw(mesh, profile(s, end, 0., 0.));
        }
    }
}

struct Frame<'a> {
    grid: &'a dyn Elevation,
    across: Vec2,
    center: Vec2,
}

impl Frame<'_> {
    fn draw(&self, mesh: &mut Mesh, dimensions: [f32; 19]) {
        let [
            _,
            _,
            _,
            _,
            _,
            cap,
            solid,
            axis,
            w,
            d,
            top,
            bw,
            bd,
            base,
            pw,
            pd,
            low,
            high,
            embed,
        ] = dimensions;
        if solid > 0. {
            self.pier(mesh, 0., [w, d], top, embed);
            self.block(mesh, BEAM, 0., [bw, bd], [base, cap]);
            return;
        }
        for offset in [-axis, axis] {
            self.pier(mesh, offset, [w, d], top, embed);
            self.block(mesh, BEAM, offset, [pw, pd], [low, high]);
        }
        self.block(mesh, SHAFT, 0., [bw, bd], [base, cap]);
    }

    fn corners(&self, offset: f32, [w, d]: [f32; 2]) -> [Vec2; 4] {
        let at = self.center + self.across * offset;
        let (x, y) = (self.across * w, self.across.perp() * d);
        [at - x - y, at + x - y, at + x + y, at - x + y]
    }

    fn pier(&self, mesh: &mut Mesh, offset: f32, size: [f32; 2], top: f32, embed: f32) {
        let mut bottom = top;
        // Sample both long edges of abutments across the grade.
        let [a, b, c, d] = self.corners(offset, size);
        let steps = (size[0] * 2.).ceil() as usize;
        for i in 0..=steps {
            let t = i as f32 / steps as f32;
            for p in [a.lerp(b, t), d.lerp(c, t)] {
                bottom = bottom.min(self.grid.at(p.x, -p.y) - embed);
            }
        }
        if bottom < top {
            self.block(mesh, SHAFT, offset, size, [bottom, top]);
        }
    }

    fn block(
        &self,
        mesh: &mut Mesh,
        color: Rgb,
        offset: f32,
        size: [f32; 2],
        [low, high]: [f32; 2],
    ) {
        let face = |z| self.corners(offset, size).map(|p| [p.x, p.y, z]);
        let (a, b) = (face(low), face(high));
        let mut quad = |[a, b, c, d]: [[f32; 3]; 4]| {
            mesh.tri(color, [a, b, c]);
            mesh.tri(color, [a, c, d]);
        };
        quad(b);
        quad([a[3], a[2], a[1], a[0]]);
        for i in 0..4 {
            let j = (i + 1) % 4;
            quad([a[i], a[j], b[j], b[i]]);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::{Kind, Roadway, Station};
    use super::*;

    fn deck(x: f32) -> Span {
        let at = |x| Station {
            p: Vec2::new(x, 0.),
            normal: Vec2::Y,
            ground: 216.,
            fill: false,
            grade: Some(226.),
        };
        Span {
            road: Roadway {
                oneway: false,
                lanes: 0,
                bridge: false,
                level: 1,
                id: 1,
                kind: Kind::Main,
                width: 4.3,
            },
            a: at(x),
            b: at(x + 3.),
            distance: x,
        }
    }

    #[test]
    fn boundary_frame_belongs_to_one_street_page_in_full() {
        let spans = [deck(0.), deck(3.)];
        let crossings = Crossings::new(&spans);
        let count = |west, south| {
            let grid = crate::geodata::Raster {
                west,
                south,
                step: 32.,
                side: 3,
                heights: vec![216.; 9],
            };
            let mut mesh = Mesh::default();
            draw(&mut mesh, &spans, &crossings, &grid);
            mesh.footprints().count()
        };
        let full = count(-32., -32.);
        assert!(full > 0);
        assert_eq!(count(0., 0.), full);
        assert_eq!(count(-64., 0.), 0);
        assert_eq!(count(0., -64.), 0);
        assert_eq!(count(-64., -64.), 0);
    }

    #[test]
    fn places_caps_clear_of_traffic_far_below_and_ignores_fill() {
        let spans: Vec<_> = (0..=24).map(|i| deck(3. * i as f32)).collect();
        let mut below = deck(27.);
        below.road.id = 2;
        below.a.grade = None;
        below.b.grade = None;
        below.a.p.y = 6.;
        below.b.p.y = 6.;
        let roads = [below];
        let streets = Crossings::new(&roads);
        assert!(!clear(&spans[9], &streets));
        let selected: Vec<_> = stations(&spans, &streets)
            .iter()
            .map(|s| s.distance)
            .collect();
        assert_eq!(selected, [0., 39., 72.]);
        let mut fill = deck(0.);
        fill.a.fill = true;
        assert!(!elevated(&fill));
        assert!(!elevated(&below));
    }
}
