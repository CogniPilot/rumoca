//! Use a mapped perimeter when available. A point-only skating rink is
//! aligned to its closest path and bounded by the surrounding walks.
use super::{Layer, Material, Rgb, Vec2, dimensions, distance, polygon, rules, wall};
use std::f32::consts::FRAC_PI_2;

pub(super) struct Court {
    center: Vec2,
    axis: Vec2,
    half: Vec2,
    corner: f32,
    lift: f32,
    stripe: f32,
    paint: Rgb,
    sport: u8,
}

impl Court {
    fn fit(center: Vec2, axis: Vec2, size: Vec2, clearance: Vec2, sport: u8) -> Self {
        let [length, breadth, corner, lift, stripe, r, g, b] = rules::road_court::evaluate(
            [
                sport as f32,
                size.x,
                size.y,
                clearance.y,
                clearance.x,
                dimensions().pavement_height,
            ]
            .map(f64::from),
        )
        .map(|x| x as f32);
        Self {
            center,
            axis,
            half: Vec2::new(length, breadth) / 2.,
            corner,
            lift,
            stripe,
            paint: [r, g, b],
            sport,
        }
    }

    fn local(&self, point: Vec2) -> Vec2 {
        self.center + self.axis * point.x + self.axis.perp() * point.y
    }

    pub(super) fn outline(&self) -> Vec<Vec2> {
        if self.half.min_element() < 2. {
            return vec![];
        }
        let mut points = vec![];
        for (i, sign) in [
            Vec2::ONE,
            Vec2::new(-1., 1.),
            Vec2::NEG_ONE,
            Vec2::new(1., -1.),
        ]
        .into_iter()
        .enumerate()
        {
            let center = (self.half - self.corner) * sign;
            for k in 0..=if self.corner > 0. { 6 } else { 0 } {
                let angle = (i as f32 + k as f32 / 6.) * FRAC_PI_2;
                points.push(self.local(center + Vec2::from_angle(angle) * self.corner));
            }
        }
        points.push(points[0]);
        points
    }

    pub(super) fn draw(&self, layer: &mut Layer<'_>, detailed: bool) {
        self.surface(layer, &self.outline(), detailed)
    }

    fn surface(&self, layer: &mut Layer<'_>, points: &[Vec2], detailed: bool) {
        if points.len() < 4 || points.first() != points.last() {
            return;
        }
        polygon(
            layer,
            points,
            self.paint,
            self.lift,
            detailed && self.sport != 1 && self.sport != 4,
        );
        if !detailed || self.half.min_element() < 2. {
            return;
        }
        if self.sport == 5 {
            for &[a, b] in points.array_windows() {
                // Leave a gate at the middle of one long side.
                let edge = b - a;
                if edge.dot(self.axis) > 4. {
                    let mid = a.midpoint(b);
                    for pair in [[a, mid - self.axis], [mid + self.axis, b]] {
                        wall(
                            layer,
                            pair,
                            0.16,
                            self.lift,
                            self.lift + 0.87,
                            [0.61, 0.60, 0.55],
                        );
                    }
                } else {
                    wall(
                        layer,
                        [a, b],
                        0.16,
                        self.lift,
                        self.lift + 0.87,
                        [0.61, 0.60, 0.55],
                    );
                }
            }
        }
        self.lines(layer);
    }

    fn lines(&self, layer: &mut Layer<'_>) {
        let color = if self.sport == 5 {
            [0.71, 0.69, 0.58]
        } else {
            [0.83, 0.82, 0.75]
        };
        let mut stripe = |a: Vec2, b: Vec2| {
            let side = (b - a).normalize_or_zero().perp() * (self.stripe * 0.5);
            let point = |p| self.local(p).extend(self.lift + 0.009).to_array();
            layer.band(
                Material::Plain,
                color,
                [point(a - side), point(b - side)],
                [point(a + side), point(b + side)],
            );
        };
        let h = self.half * if self.sport == 5 { 0.68 } else { 0.90 };
        let along = Vec2::X * h.x;
        let across = Vec2::Y * h.y;
        for sign in [-1., 1.] {
            let e = sign * along;
            let s = sign * across;
            stripe(e - across, e + across);
            stripe(s - along, s + along);
            if self.sport == 2 {
                stripe(s * 0.75 - along, s * 0.75 + along);
                stripe(e * 0.54 - across * 0.75, e * 0.54 + across * 0.75);
            }
        }
        let intervals = if self.sport == 4 {
            10
        } else if self.sport == 5 {
            4
        } else {
            2
        };
        for i in 1..intervals {
            let x = along * (2. * i as f32 / intervals as f32 - 1.);
            stripe(x - across, x + across);
        }
        if self.sport == 2 || self.sport == 5 {
            stripe(-along * 0.54, along * 0.54);
        }
        if self.sport == 1 || self.sport == 3 {
            let at = |i| Vec2::from_angle(i as f32 * std::f32::consts::TAU / 32.) * (h.y * 0.25);
            for i in 0..32 {
                stripe(at(i), at(i + 1));
            }
        }
    }
}

pub(super) fn rink(center: Vec2, lines: &[[Vec2; 2]]) -> Court {
    let nearest = lines
        .iter()
        .filter(|[a, b]| a.distance_squared(*b) > 4.)
        .min_by(|a, b| distance(center, **a).total_cmp(&distance(center, **b)));
    let axis = nearest.map_or(Vec2::X, |[a, b]| (*b - *a).normalize());
    let mut clear = Vec2::new(26., 14.);
    for &[a, b] in lines {
        let d = b - a;
        let t = ((center - a).dot(d) / d.length_squared().max(0.01)).clamp(0., 1.);
        let p = a + t * d - center;
        let (x, y) = (axis.dot(p).abs(), axis.perp_dot(p).abs());
        if x < y {
            clear.y = clear.y.min(y);
        } else if y < clear.y {
            clear.x = clear.x.min(x);
        }
    }
    Court::fit(center, axis, Vec2::ZERO, clear, 5)
}

pub(super) fn pitch(points: &[Vec2], sport: &str, detailed: bool, layer: &mut Layer<'_>) {
    if points.len() < 4 || points.len() > 2048 || points.first() != points.last() {
        return;
    }
    let code = match sport {
        "soccer" | "football" => 1,
        "tennis" => 2,
        "basketball" => 3,
        "american_football" => 4,
        "ice_skating" | "ice_hockey" => 5,
        _ => return,
    };
    let axis = points
        .array_windows()
        .map(|&[a, b]| b - a)
        .max_by(|u, v| u.length_squared().total_cmp(&v.length_squared()))
        .unwrap_or_default()
        .normalize_or_zero();
    let center = points[0];
    let projected = points
        .iter()
        .map(|&p| Vec2::new(axis.dot(p - center), axis.perp_dot(p - center)))
        .collect::<Vec<_>>();
    let [lo, hi] = super::bounds(&projected);
    let mid = lo.midpoint(hi);
    let court = Court::fit(
        center + axis * mid.x + axis.perp() * mid.y,
        axis,
        hi - lo,
        Vec2::ZERO,
        code,
    );
    // Omit rectangular markings on irregular or clipped polygons.
    let area: f32 = projected.array_windows().map(|&[a, b]| a.perp_dot(b)).sum();
    let expected = 2. * (hi.x - lo.x) * (hi.y - lo.y);
    court.surface(layer, points, detailed && area.abs() >= 0.86 * expected);
}
