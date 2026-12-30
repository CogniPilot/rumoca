//! Billboard history for deposits left in world space. A retired emitter
//! keeps its path until the final ParticleMotion sample has faded.
use super::particle_motion;
use std::collections::{BTreeMap, VecDeque};

pub type Billboard = [f32; 11];

#[derive(Clone, Copy)]
pub struct Deposit {
    pub time: f64,
    pub position: [f64; 3],
    pub strength: f64,
    pub kind: u8,
}

#[derive(Clone, Copy)]
struct Point {
    deposit: Deposit,
    seed: f64,
    faded: bool,
}

impl Point {
    fn new(deposit: Deposit, seed: f64) -> Self {
        Self {
            deposit,
            seed,
            faded: false,
        }
    }

    fn billboard(&mut self, time: f64) -> Option<Billboard> {
        let source = self.deposit;
        if self.faded || time < source.time {
            return None;
        }
        let [size, opacity, angle, east, north, up, _] = particle_motion(
            f64::from(source.kind),
            time - source.time,
            self.seed,
            source.strength,
        );
        if f64::from(opacity) < 0.008 {
            // ParticleMotion fades monotonically. Retain the point for path
            // spacing and seed order, but retire its draw work once invisible.
            self.faded = true;
            return None;
        }
        // Match the host's Y-up world transform and the smoke/vapor atlas slots.
        let [x, y, z] = source.position;
        Some([
            (x + f64::from(east)) as f32,
            (y + f64::from(up)) as f32,
            (z - f64::from(north)) as f32,
            f32::from(source.kind == 0),
            size,
            opacity,
            angle,
            1.,
            1.,
            1.,
            1.,
        ])
    }
}

#[derive(Default)]
pub struct Trails {
    paths: BTreeMap<u32, VecDeque<Point>>,
    rows: Vec<Billboard>,
}

fn subdivisions(a: [f64; 3], b: [f64; 3]) -> usize {
    let squared = a
        .into_iter()
        .zip(b)
        .map(|(x, y)| (x - y) * (x - y))
        .sum::<f64>();
    // Limit gaps between billboards and bound work after a long frame.
    (squared.sqrt() / 0.52).ceil().clamp(1., 42.) as usize
}

impl Trails {
    pub fn emit(&mut self, id: u32, to: Deposit, launch: Option<(Deposit, f64)>) {
        let path = self.paths.entry(id).or_default();
        if path.is_empty()
            && let Some((deposit, seed)) = launch
        {
            path.push_back(Point::new(deposit, seed));
        }
        if let Some(previous) = path.back() {
            let from = previous.deposit;
            if from.time == to.time {
                return;
            }
            let steps = subdivisions(from.position, to.position);
            for i in 1..steps {
                let f = i as f64 / steps as f64;
                let position =
                    std::array::from_fn(|j| from.position[j] * (1. - f) + to.position[j] * f);
                let time = from.time + (to.time - from.time) * i as f64 / steps as f64;
                let deposit = Deposit {
                    position,
                    time,
                    ..to
                };
                path.push_back(Point::new(deposit, path.len() as f64 + to.time));
            }
        }
        path.push_back(Point::new(to, path.len() as f64 + to.time));
    }

    pub fn draw(&mut self, time: f64, capacity: usize) -> &[Billboard] {
        self.rows.clear();
        self.paths.retain(|_, path| {
            while path.front().is_some_and(|p| time - p.deposit.time > 4.1) {
                path.pop_front();
            }
            if self.rows.len() < capacity {
                let live = path.iter_mut().filter_map(|point| point.billboard(time));
                self.rows.extend(live.take(capacity - self.rows.len()));
            }
            !path.is_empty()
        });
        &self.rows
    }

    pub fn rows(&self) -> &[Billboard] {
        &self.rows
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn deposit(time: f64, x: f64, kind: u8) -> Deposit {
        Deposit {
            time,
            position: [x, 4., -12.],
            strength: 0.95,
            kind,
        }
    }

    #[test]
    fn samples_the_committed_path_once_and_retires_a_faded_emitter() {
        let mut trails = Trails::default();
        let start = deposit(0., 0., 1);
        let end = deposit(0.04, 1., 1);
        trails.emit(10, end, Some((start, 53.)));
        trails.emit(10, end, Some((start, 53.)));
        let rows = trails.draw(0.04, 12);
        assert_eq!(rows.len(), 3);
        for (i, (age, seed)) in [(0.04, 53.), (0.02, 1.04), (0., 2.04)]
            .into_iter()
            .enumerate()
        {
            let [size, alpha, angle, x, y, z, _] = particle_motion(1., age, seed, 0.95);
            assert_eq!(
                rows[i],
                [
                    0.5 * i as f32 + x,
                    4. + z,
                    -12. - y,
                    0.,
                    size,
                    alpha,
                    angle,
                    1.,
                    1.,
                    1.,
                    1.,
                ]
            );
        }
        assert!(trails.draw(3.5, 12).is_empty());
        assert!(trails.paths[&10].iter().all(|point| point.faded));
        assert!(trails.draw(4.2, 12).is_empty());
        assert!(trails.paths.is_empty());
    }

    #[test]
    fn a_bounded_batch_does_not_drop_retained_points_or_change_atlas_layers() {
        let mut trails = Trails::default();
        trails.emit(0, deposit(0., 0., 0), None);
        trails.emit(1, deposit(0., 0., 1), None);
        assert_eq!(trails.draw(0., 1).len(), 1);
        let all = trails.draw(0.01, 12);
        assert_eq!(all.len(), 2);
        assert_eq!([all[0][3], all[1][3]], [1., 0.]);
        trails.emit(0, deposit(0.04, 4000., 0), None);
        assert_eq!(trails.draw(0.04, 100).len(), 44);
    }
}
