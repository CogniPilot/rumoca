//! Mapped pedestrian flights never participate in road junctions or traffic.
//! Keep tread and railing contacts with their owning detailed street page.
use super::{Elevation, Layer, Mesh, Rgb};
use crate::{
    geodata::Way,
    rules::{road_steps, road_tread},
};
use glam::Vec2;

const STEEL: Rgb = [0.072, 0.084, 0.092];
const EDGE: Rgb = [0.53, 0.50, 0.43];

struct Flight<'a> {
    mesh: &'a mut Mesh,
    grid: &'a dyn Elevation,
    origin: Vec2,
    along: Vec2,
    half: f32,
    color: Rgb,
}
struct FlightPlan {
    count: usize,
    total: f32,
    grade: f32,
    rails: f64,
}

impl FlightPlan {
    fn read(way: &Way, points: &[Vec2]) -> Self {
        let tag = |key: &str| way.tags.get(key).map_or("", String::as_str);
        let count = tag("step_count").parse().unwrap_or(0);
        let total = points.array_windows().map(|[a, b]| a.distance(*b)).sum();
        let grade = match tag("incline") {
            "up" => 0.25,
            "down" => -0.25,
            text => {
                text.trim_end_matches('%')
                    .parse::<f32>()
                    .ok()
                    .filter(|v| v.is_finite())
                    .unwrap_or(0.)
                    .clamp(-100., 100.)
                    * 0.01
            }
        };
        let rails = match tag("handrail") {
            "yes" | "both" => 1.,
            "left" => 2.,
            "right" => 3.,
            "no" => 4.,
            _ => 0.,
        };
        Self {
            count,
            total,
            grade,
            rails,
        }
    }
}

pub(super) fn draw(
    layer: &mut Layer<'_>,
    way: &Way,
    points: &[Vec2],
    half: f32,
    lift: f32,
    color: Rgb,
) -> bool {
    let Some(grid) = layer.ground else {
        return false;
    };
    let plan = FlightPlan::read(way, points);
    let mut flights = Vec::new();
    let ground = |p: Vec2| grid.at(p.x, -p.y);
    for &[a, b] in points.array_windows() {
        let length = a.distance(b);
        let dims = road_steps::evaluate([
            length.into(),
            plan.total.into(),
            (ground(b) - ground(a)).into(),
            half.into(),
            plan.count as f64,
            plan.grade.into(),
            plan.rails,
        ])
        .map(|v| v as f32);
        if dims[0] < 1. {
            return false;
        }
        flights.push((a, b, length, dims));
    }
    for (a, b, length, dims) in flights {
        let mut flight = Flight {
            mesh: layer.mesh,
            grid,
            origin: a,
            along: (b - a) / length,
            half,
            color,
        };
        flight.run(length, dims, lift, plan.grade);
    }
    true
}

impl Flight<'_> {
    fn point(&self, x: f32, y: f32) -> Vec2 {
        self.origin + self.along * x + self.along.perp() * y
    }

    // A strip is owned by its centre. This also keeps its contact and tread
    // together when the tile boundary cuts through a railing.
    fn owns(&self, x: f32) -> bool {
        self.grid.owns([self.point(x, 0.).extend(0.); 3])
    }

    fn contact(&mut self, x: f32, y: f32, width: f32, half: f32, lo: f32, hi: f32) {
        let center = self.point(x, y);
        self.mesh.stair_boxes.push([
            center.x,
            center.y,
            (lo + hi) / 2.,
            width / 2.,
            half,
            (hi - lo) / 2.,
            self.along.to_angle(),
        ]);
    }

    fn level(&self, x: f32, start: f32, end: f32, lift: f32, grade: f32) -> [f32; 2] {
        let mut low = f32::INFINITY;
        let mut high = f32::NEG_INFINITY;
        for at in [start, end] {
            for side in [-self.half, 0., self.half] {
                let p = self.point(at, side);
                let h = self.grid.at(p.x, -p.y);
                low = low.min(h);
                high = high.max(h);
            }
        }
        road_tread::evaluate([low, high, lift, grade, x].map(f64::from)).map(|v| v as f32)
    }

    fn run(&mut self, length: f32, dims: [f32; 7], lift: f32, grade: f32) {
        let [count, left, right, height, gauge, posts, nose] = dims;
        let pitch = length / count;
        let levels = (0..count as usize)
            .map(|i| {
                let from = i as f32 * pitch;
                self.level((i as f32 + 0.5) / count, from, from + pitch, lift, grade)
            })
            .collect::<Vec<_>>();
        for (i, &[top, base]) in levels.iter().enumerate() {
            let start = i as f32 * pitch;
            if !self.owns(start + pitch / 2.) {
                continue;
            }
            let before = if i == 0 { base } else { levels[i - 1][0] };
            let after = levels.get(i + 1).map_or(base, |next| next[0]);
            self.tread(start, pitch, nose, [top, base, before, after]);
            self.contact(start + pitch / 2., 0., pitch, self.half, base, top);
        }
        for (enabled, direction) in [(left, 1.), (right, -1.)] {
            if enabled > 0. {
                self.handrail(&levels, length, posts, height, gauge, direction);
            }
        }
    }

    fn tread(&mut self, start: f32, pitch: f32, nose: f32, [top, base, before, after]: [f32; 4]) {
        let end = start + pitch;
        let edge =
            |x: f32, z: f32| [-self.half, self.half].map(|s| self.point(x, s).extend(z).to_array());
        let [a, b] = edge(start, top);
        let [c, d] = edge(end, top);
        let [a0, b0] = edge(start, base);
        let [c0, d0] = edge(end, base);
        let front = if before < after { start } else { end - nose };
        let [l0, r0] = edge(front, top + 0.003);
        let [l1, r1] = edge(front + nose, top + 0.003);
        let from = edge(start, before);
        let to = edge(end, after);
        self.mesh.plain.strip(EDGE, [l0, l1], [r0, r1]);
        if before < top {
            self.mesh.concrete.strip(self.color, from, [a, b]);
        }
        if after < top {
            self.mesh.concrete.strip(self.color, [c, d], to);
        }
        self.mesh.concrete.strip(self.color, [a, c], [b, d]);
        self.mesh.concrete.strip(self.color, [a0, c0], [a, c]);
        self.mesh.concrete.strip(self.color, [d0, b0], [d, b]);
    }

    fn handrail(
        &mut self,
        levels: &[[f32; 2]],
        length: f32,
        posts: f32,
        height: f32,
        gauge: f32,
        side: f32,
    ) {
        let y = side * (self.half - 1.4 * gauge);
        let endpoint = |i: usize| {
            let x = gauge + (length - 2. * gauge) * i as f32 / posts;
            let j = ((x / length * levels.len() as f32) as usize).min(levels.len() - 1);
            (x, levels[j][0])
        };
        for i in 0..=posts as usize {
            let (x, base) = endpoint(i);
            if self.owns(x) {
                self.bar(
                    [x - gauge / 2., x + gauge / 2.],
                    y,
                    [base, base],
                    height,
                    gauge,
                );
                self.contact(x, y, gauge, gauge / 2., base, base + height);
            }
            if i == 0 {
                continue;
            }
            let (u, b) = endpoint(i - 1);
            if !self.owns((x + u) / 2.) {
                continue;
            }
            self.bar([u, x], y, [b + height, base + height], gauge, gauge);
            let slices = ((base - b).abs() / gauge).ceil().clamp(1., 16.) as usize;
            for j in 0..slices {
                let t = (j as f32 + 0.5) / slices as f32;
                let low = b + (base - b) * t + height;
                self.contact(
                    u + (x - u) * t,
                    y,
                    (x - u) / slices as f32,
                    gauge / 2.,
                    low,
                    low + gauge,
                );
            }
        }
    }

    fn bar(&mut self, [a, b]: [f32; 2], y: f32, [lo, hi]: [f32; 2], height: f32, width: f32) {
        let end = |x: f32, base: f32| {
            let edge = |side| self.point(x, y + side);
            [(-0.5_f32, 0.), (0.5, 0.), (0.5, height), (-0.5, height)]
                .map(|(s, h)| edge(s * width).extend(base + h).to_array())
        };
        let p = end(a, lo);
        let q = end(b, hi);
        for i in 0..4 {
            let j = (i + 1) % 4;
            self.mesh.plain.strip(STEEL, [p[i], p[j]], [q[i], q[j]]);
        }
        self.mesh.plain.strip(STEEL, [p[1], p[0]], [p[2], p[3]]);
        self.mesh.plain.strip(STEEL, [q[0], q[1]], [q[3], q[2]]);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{geodata::Raster, preview::glb};
    use serde_json::json;

    fn steps(height: f32, handrail: &str) -> Mesh {
        let way: Way = serde_json::from_value(json!({"id":2,"type":"way","tags":{
          "step_count":"8","highway":"steps","handrail":handrail
        }}))
        .unwrap();
        let grid = Raster {
            west: 0.,
            south: 0.,
            step: 8.,
            side: 2,
            heights: vec![2., height, 2., height],
        };
        let mut mesh = Mesh::default();
        let mut layer = Layer {
            mesh: &mut mesh,
            step: 8.,
            ground: Some(&grid),
        };
        let path = [Vec2::new(0., -2.), Vec2::new(8., -2.)];
        assert!(draw(&mut layer, &way, &path, 1., 0.03, [0.3; 3]));
        mesh
    }

    #[test]
    fn mapped_stairs_are_grounded_with_exact_level_tread_contacts() {
        for grade in [1., 2., 3.] {
            let mesh = steps(grade, "no");
            assert_eq!(mesh.stair_boxes.len(), 8);
            for (i, &[x, y, z, hx, hy, hz, _]) in mesh.stair_boxes.iter().enumerate() {
                assert_eq!([x, y, hx, hy], [i as f32 + 0.5, -2., 0.5, 1.]);
                let level = |u: f32| 2. + (grade - 2.) * u / 8.;
                let (a, b) = (level(x - hx), level(x + hx));
                assert!(z - hz < a.min(b) && (z + hz - a.max(b) - 0.048).abs() < 1e-5);
                for side in [-hx, hx] {
                    assert!(
                        mesh.concrete
                            .vertices
                            .iter()
                            .any(|p| p.position.x == x + side
                                && (p.position.y - z - hz).abs() < 1e-5)
                    );
                }
            }
        }
    }

    #[test]
    fn railing_follows_mapped_side_and_replays_in_ground_glb() -> anyhow::Result<()> {
        let mesh = steps(3., "right");
        let rows = mesh.stair_boxes.clone();
        let rails = &rows[8..];
        assert!(rails.len() > 5 && rails.iter().all(|r| r[1] < -2.));
        let bytes = mesh.ground_glb("Estimated street surfaces")?;
        let (doc, _) = glb::decode(&bytes)?;
        let saved: Vec<[f32; 7]> =
            serde_json::from_value(doc["scenes"][0]["extras"]["stairBoxes"].clone())?;
        assert_eq!(rows, saved);
        assert_eq!(
            bytes,
            steps(3., "right").ground_glb("Estimated street surfaces")?
        );
        Ok(())
    }
}
