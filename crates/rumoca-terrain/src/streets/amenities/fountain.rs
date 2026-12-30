//! Draped plaza and level basin. Leave the approaches open where a path
//! intersects the rim, including on the opposite side of a tile seam.
use super::{Layer, Material, Plaza, Vec2, distance, polygon, wall};
use std::f32::consts::TAU;

impl Plaza {
    pub(super) fn draw(&self, layer: &mut Layer<'_>, paths: &[[Vec2; 2]], detailed: bool) {
        let count = if detailed { 48 } else { 16 };
        let direction = |i| Vec2::from_angle(TAU * i as f32 / count as f32);
        if self.deck > 0. {
            let mut points: Vec<_> = (0..count)
                .map(|i| self.center + direction(i) * self.deck)
                .collect();
            points.push(points[0]);
            polygon(layer, &points, [0.45, 0.279, 0.196], self.lift, detailed);
            if detailed {
                for &[a, b] in points.array_windows() {
                    let mid = a.midpoint(b);
                    let edge = |p: Vec2| p.lerp(self.center, 0.045);
                    let top = |p: Vec2| p.extend(self.lift + 0.012).to_array();
                    layer.band(
                        Material::Concrete,
                        [0.62, 0.57, 0.46],
                        [top(a), top(b)],
                        [top(edge(a)), top(edge(b))],
                    );
                    if paths
                        .iter()
                        .filter(|pair| {
                            pair.iter()
                                .any(|&p| p.distance(self.center) > self.deck + 0.3)
                        })
                        .all(|&pair| distance(mid, pair) > 3.1)
                    {
                        wall(
                            layer,
                            [a, b],
                            0.27,
                            self.lift,
                            self.lift + 0.52,
                            [0.58, 0.54, 0.45],
                        );
                    }
                }
            }
        }
        let Some(grid) = layer.ground else {
            return;
        };
        if !grid.owns([self.center.extend(0.); 3]) || self.basin <= 0. {
            return;
        }
        let water = (0..count)
            .map(|i| self.center + direction(i) * self.basin)
            .map(|p| grid.at(p.x, -p.y))
            .fold(grid.at(self.center.x, -self.center.y), f32::max)
            + self.lift
            + self.lip * 0.72;
        let rim = self.basin * 0.91;
        let top = water + self.lip * 0.28;
        for i in 0..count {
            let (a, b) = (direction(i), direction(i + 1));
            let ring = |r: f32, h: f32| [a, b].map(|p| (self.center + p * r).extend(h).to_array());
            let low = [a, b].map(|p| {
                let point = self.center + p * self.basin;
                point.extend(grid.at(point.x, -point.y) - 0.07).to_array()
            });
            let outer = ring(self.basin, top);
            layer.mesh.plain.strip([0.36, 0.32, 0.26], low, outer);
            layer
                .mesh
                .plain
                .strip([0.72, 0.65, 0.52], outer, ring(rim, top));
            layer
                .mesh
                .plain
                .strip([0.4, 0.35, 0.29], ring(rim, top), ring(rim, water));
            let [p, q] = ring(rim, water);
            layer.mesh.plain.tri(
                [0.05, 0.234, 0.283],
                [self.center.extend(water).to_array(), p, q],
            );
            if !detailed {
                continue;
            }
            let base = ring(rim * 0.33, water);
            let middle = ring(rim * 0.105, water + self.jet * 0.42);
            let crest = ring(rim * 0.026, water + self.jet);
            layer.mesh.plain.strip([0.45, 0.67, 0.74], base, middle);
            layer.mesh.plain.strip([0.68, 0.86, 0.92], middle, crest);
            layer.mesh.plain.tri(
                [0.84, 0.94, 0.99],
                [
                    self.center.extend(water + self.jet * 1.04).to_array(),
                    crest[0],
                    crest[1],
                ],
            );
        }
        if detailed {
            let bottom = grid.at(self.center.x, -self.center.y) - 0.1;
            // Parallel chords describe a filled circular barrier more closely than its bounding box.
            for i in -3..=3 {
                let y = self.basin * (2. * i as f32 / 7.);
                layer.mesh.stair_boxes.push([
                    self.center.x,
                    self.center.y + y,
                    (top + bottom) / 2.,
                    (self.basin * self.basin - y * y).sqrt(),
                    self.basin / 7.,
                    (top - bottom) / 2.,
                    0.,
                ]);
            }
        }
    }
}
