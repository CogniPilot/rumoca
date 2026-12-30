//! Continue a pedestrian crossing outwards until the surveyed bank can take the deck.

use super::{Crossing, EXTENT, FINISH, Grid, STEP, rules, station};
use glam::{Vec2, Vec3};

struct Ramp {
    start: Vec3,
    dir: Vec2,
    half: f32,
    run: f32,
    grade: f32,
    depth: f32,
}

impl Ramp {
    /// Sample full-width sections in order. Never treat a clamped grid edge as a bank.
    fn fit(grid: &Grid, start: Vec3, dir: Vec2, half: f32) -> Option<Self> {
        let across = dir.perp() * half;
        let height = |p: Vec2| grid.at(p.x, -p.y);
        for i in 1..=48 {
            let run = 2. * i as f32;
            let c = start.truncate() + dir * run;
            let ahead = c + 2. * dir;
            if (ahead.abs() + across.abs()).max_element() >= grid.size / 2. {
                break;
            }
            let [accepted, landing, depth] = rules::bridge_profile::evaluate(
                [
                    start.z,
                    run,
                    2. * half,
                    height(c - across),
                    height(c),
                    height(c + across),
                    height(ahead),
                ]
                .map(f64::from),
            )
            .map(|v| v as f32);
            if accepted > 0. {
                return Some(Self {
                    start,
                    dir,
                    half,
                    run,
                    grade: (landing - start.z) / run,
                    depth,
                });
            }
        }
        None
    }

    fn at(&self, distance: f32) -> Vec3 {
        self.start + self.dir.extend(self.grade) * distance
    }

    fn prepare(&self, grid: &mut Grid, trees: &mut Vec<[f32; 5]>) {
        let local = |e, n| {
            let delta = Vec2::new(e, n) - self.start.truncate();
            (delta.dot(self.dir), delta.dot(self.dir.perp()).abs())
        };
        trees.retain(|&[x, y, _, r, _]| {
            let (along, across) = local(x, y);
            along < -r || along > self.run + r || across > self.half + r
        });
        let reach = self.dir.abs().element_sum() * grid.size / EXTENT as f32;
        for i in 0..grid.z.len() {
            let [e, ground, south] = grid.position([i % STEP, i / STEP]);
            let (along, across) = local(e, -south);
            if along < -reach || along > self.run + reach || across > self.half + reach {
                continue;
            }
            let [height] = rules::bridge_bed::evaluate(
                [ground, self.start.z, self.grade, self.run, along, reach].map(f64::from),
            );
            grid.z[i] = height as f32;
        }
    }

    fn extend(&self, deck: &mut Crossing, spacing: f32, has_first_post: bool) {
        let count = (self.run / spacing).ceil();
        let step = self.run / count;
        let across = self.dir.perp().extend(0.);
        let member = |i: f64, side: f64| {
            rules::river_member::evaluate([
                i,
                0.,
                count.into(),
                side,
                step.into(),
                self.half.into(),
                0.,
                0.,
            ])
            .map(|v| v as f32)
        };
        let [_, _, _, _, _, _, _, tread, _, offset, _] = member(2., 1.);
        let ends = [self.start, self.at(self.run)];
        deck.mesh.sweep(
            FINISH[0],
            ends,
            [across; 2],
            [-self.half, self.half],
            [-self.depth, -tread],
            [false, true],
        );
        let mid = self.at(0.5 * self.run);
        deck.decks.push(
            [
                mid.x,
                mid.y,
                mid.z,
                self.dir.x,
                self.dir.y,
                self.run * 0.5,
                self.half,
                self.grade,
                self.depth,
            ]
            .map(f64::from),
        );
        for side in [-1., 1.] {
            // Reuse the tread, curb and rail profiles. The thinner approach
            // slab spans the bank cut without any intermediate posts below.
            for part in [2, 3, 4, 5, 12] {
                let [_, mat, _, y, z, _, w, h, ..] = member(part as f64, side);
                let mesh = match part {
                    2 => &mut deck.pavers,
                    4 | 5 => &mut deck.hardware,
                    _ => &mut deck.mesh,
                };
                mesh.sweep(
                    FINISH[mat as usize - 1],
                    ends,
                    [across; 2],
                    [y - w / 2., y + w / 2.],
                    [z - offset - h / 2., z - offset + h / 2.],
                    [false, true],
                );
            }
            let [_, mat, _, y, z, l, w, h, ..] = member(6., side);
            for i in 0..=count as usize {
                let p = self.at(step * i as f32) + across * y + Vec3::Z * (z - offset);
                let axes = [
                    self.dir.extend(self.grade) * l / 2.,
                    across * w / 2.,
                    Vec3::Z * h / 2.,
                ];
                if i > 0 || !has_first_post {
                    deck.hardware.block(FINISH[mat as usize - 1], p, axes);
                }
                if i > 0 {
                    let c = p - self.dir.extend(self.grade) * (step / 2.);
                    deck.solids.push([
                        c.x,
                        c.y,
                        c.z,
                        step / 2.,
                        w / 2.,
                        (h + step * self.grade.abs()) / 2.,
                        self.dir.to_angle(),
                    ]);
                }
            }
        }
    }
}

pub(super) fn connect(deck: &mut Crossing, grid: &mut Grid, trees: &mut Vec<[f32; 5]>) {
    let (a, count) = station(0);
    let b = station(count).0;
    let dir = (b - a).truncate().normalize();
    let ends = [deck.decks.first().copied(), deck.decks.last().copied()];
    for ((p, outward, posted), row) in [(a, -dir, true), (b, dir, false)].into_iter().zip(ends) {
        let Some([_, _, _, _, _, span, half, ..]) = row else {
            continue;
        };
        let offset =
            rules::river_member::evaluate([1., 0., count as f64, 0., 2. * span, half, 0., 0.])[9];
        let start = p + Vec3::Z * offset as f32;
        if let Some(ramp) = Ramp::fit(grid, start, outward, half as f32) {
            ramp.prepare(grid, trees);
            ramp.extend(deck, 2. * span as f32, posted);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn oriented_approach_spans_a_cut_and_does_not_raise_the_underpass() {
        let start = Vec3::new(-20., 50., 15.);
        let dir = Vec2::new(0.8, -0.6);
        let mut grid = Grid {
            size: EXTENT as f32,
            z: vec![10.; STEP * STEP],
        };
        for i in 0..grid.z.len() {
            let [x, _, south] = grid.position([i % STEP, i / STEP]);
            let d = (Vec2::new(x, -south) - start.truncate()).dot(dir);
            if d > 37. {
                grid.z[i] = 17.;
            }
        }
        let ramp = Ramp::fit(&grid, start, dir, 6.).unwrap();
        assert!((38. ..=42.).contains(&ramp.run));
        assert!((0. ..=0.065).contains(&ramp.grade));
        let track = ramp.at(26.);
        let outside = [track.x + 8., track.y + 8., 10., 2., 8.];
        let mut trees = vec![[track.x, track.y, 10., 2., 8.], outside];
        ramp.prepare(&mut grid, &mut trees);
        assert_eq!(trees, [outside]);
        assert_eq!(grid.at(track.x, -track.y), 10.);
        assert!(track.z - ramp.depth - 10. > 5.);
        for lateral in [-ramp.half, 0., ramp.half] {
            let end = ramp.at(ramp.run) + dir.perp().extend(0.) * lateral;
            let step = end.z - grid.at(end.x, -end.y);
            assert!((0. ..0.04).contains(&step), "{step}");
        }
    }

    #[test]
    fn continuous_contact_from_both_ends_to_grade() {
        let mut deck = Crossing::default();
        let (_, count) = station(0);
        for i in 0..count {
            deck.bay(i);
        }
        let mut grid = Grid {
            size: 1200.,
            z: vec![165.; STEP * STEP],
        };
        connect(&mut deck, &mut grid, &mut vec![]);
        assert_eq!(deck.decks.len(), count + 2);
        for (side, end) in [0, count].into_iter().enumerate() {
            let [x, y, z, u, v, half, width, slope, depth] = deck.decks[count + side];
            let join = station(end).0.as_dvec3();
            assert!((x - u * half - join.x).abs() < 0.001 && (y - v * half - join.y).abs() < 0.001);
            assert!((z - slope * half - join.z - 0.008).abs() < 0.001);
            assert!((z + slope * half - 165.).abs() < 0.001 && slope < 0.);
            assert!((width - deck.decks[0][6]).abs() < 0.001 && depth > 0.);
        }
    }

    #[test]
    fn no_synthetic_landing_beyond_the_survey() {
        let grid = Grid {
            size: 128.,
            z: vec![10.; STEP * STEP],
        };
        assert!(Ramp::fit(&grid, Vec3::new(62., 0., 10.), Vec2::X, 4.).is_none());
        assert!(Ramp::fit(&grid, Vec3::new(0., 0., 20.), Vec2::X, 4.).is_none());
    }
}
