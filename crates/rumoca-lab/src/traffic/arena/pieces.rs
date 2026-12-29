use super::damage::{Hit, Mark};
use super::{Aircraft, Arena, Pilot, Point, add, dot, offset, unit};
use serde::Serialize;

#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod motion {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/motion.rs"));
}

// Read the rig once. The visual and the game point share one Modelica origin.
pub(super) static MOUNTS: std::sync::LazyLock<[Point; 1]> = std::sync::LazyLock::new(|| {
    let mut out = [0.; motion::Y_LEN];
    motion::refresh_algebraics(0., &mut out, &[0.; motion::P_LEN]).expect("valid initial rig");
    [["portForward", "portLeft", "portUp"].map(|name| out[motion::y_slot(name).expect("rig")])]
});

impl Aircraft {
    pub(super) fn attachment(self, [x, y, z]: Point) -> Point {
        let (s, c) = self.heading.sin_cos();
        let (p, q) = self.pitch.sin_cos();
        let (b, a) = self.bank.sin_cos();
        let left = a * y - b * z;
        let up = b * y + a * z;
        let horizontal = q * x - p * up;
        add(
            self.position,
            [
                s * horizontal - c * left,
                c * horizontal + s * left,
                p * x + q * up,
            ],
        )
    }
}

pub(super) enum Shot {
    Missile { slot: usize },
    Round { tracer: bool, delay: f64 },
}

#[derive(Clone, Serialize)]
pub struct Piece {
    pub id: u32,
    pub owner: usize,
    /// The pair (owner, entity) is stable across release from the rack.
    pub entity: u32,
    pub glow: f64,
    pub smoke: f64,
    #[serde(skip)]
    delay: f64,
    #[serde(skip)]
    carrier: Point,
    pub origin: Point,
    pub position: Point,
    pub direction: Point,
    pub missile: bool,
    pub tracer: bool,
    pub age: f64,
    #[serde(skip)]
    pub(super) decoy: Option<u32>,
    pub target: Option<usize>,
}
impl Piece {
    pub(super) fn launch(
        id: u32,
        kind: Shot,
        owner: usize,
        plane: Aircraft,
        pilot: &Pilot,
        dt: f64,
    ) -> Self {
        let direction = plane.axis();
        let missile = matches!(kind, Shot::Missile { .. });
        let (position, entity, tracer, delay) = match kind {
            Shot::Missile { slot } => {
                let [entity, x, y, z, ..] = plane.carried[slot - 1];
                ([x, y, z], entity as u32, false, dt)
            }
            Shot::Round { tracer, delay } => (plane.attachment(MOUNTS[0]), 8 + id, tracer, delay),
        };
        Self {
            id,
            owner,
            entity,
            glow: 0.,
            smoke: 0.,
            delay,
            carrier: offset(plane.position, pilot.last.unwrap_or(plane.position)).map(|v| v / dt),
            origin: position,
            position,
            direction,
            missile,
            tracer,
            age: 0.,
            decoy: None,
            // Manual releases without a lock fly straight for the whole shot.
            target: if missile && pilot.lock >= 1. {
                pilot.target
            } else {
                None
            },
        }
    }
    fn step(
        &mut self,
        dt: f64,
        mark: Option<Point>,
        flare: Option<u32>,
    ) -> Result<(f64, f64, u8), String> {
        let dt = (dt - std::mem::take(&mut self.delay)).max(0.);
        let [a, b, c] = self.direction;
        let [x, y, z] = mark
            .map(|p| unit(offset(p, self.position)))
            .unwrap_or(self.direction);
        let u = [
            dt,
            a,
            b,
            c,
            x,
            y,
            z,
            f64::from(mark.is_some()),
            f64::from(self.missile),
            self.carrier[0],
            self.carrier[1],
            self.carrier[2],
            self.id as f64,
            f64::from(flare.is_some()),
            f64::from(self.decoy.is_some()),
        ];
        let mut out = [0.; motion::Y_LEN];
        motion::refresh_algebraics(self.age, &mut out, &u)
            .map_err(|_| "Invalid game projectile")?;
        let get = |name| out[motion::y_slot(name).expect("ArcadeMotion output")];
        self.position = add(self.position, ["dx", "dy", "dz"].map(get));
        self.direction = ["nextEast", "nextNorth", "nextUp"].map(get);
        self.glow = get("glow");
        self.smoke = get("smoke");
        if get("diverted") > 0. {
            self.decoy = flare;
        }
        if get("keepMarker") < 0.5 {
            self.target = None;
        }
        self.age += dt;
        Ok((get("lifetime"), get("radius"), get("points") as u8))
    }
}

// First point of contact along the *relative* segment. Account for the
// motion of both entities, including crossings between published frames.
fn contact(start: Point, end: Point, radius: f64) -> Option<f64> {
    let ab = offset(end, start);
    let length2 = dot(ab, ab);
    let past = dot(start, start) - radius * radius;
    if past <= 0. {
        return Some(0.);
    }
    let towards = -dot(start, ab);
    let discriminant = towards * towards - length2 * past;
    if discriminant < 0. || towards <= 0. {
        return None;
    }
    let t = past / (towards + discriminant.sqrt());
    (t <= 1.).then_some(t)
}
impl Arena {
    pub(super) fn simulate(&mut self, dt: f64, flight: &[Aircraft]) -> Result<(), String> {
        let mut hits = Vec::new();
        let mut bursts = Vec::new();
        let mut expired = Vec::new();
        let mut extinguished = Vec::new();
        for (index, piece) in self.shots.iter_mut().enumerate() {
            let target = piece.target.filter(|&i| self.pilots[i].health > 0);
            let flare = target
                .filter(|&i| self.pilots[i].defense.burning > 0.)
                .and_then(|i| {
                    self.events
                        .iter()
                        .rev()
                        .find(|e| e.plane == i && e.ember.is_some())
                })
                .map(|e| e.id);
            let ember = |id| {
                self.events
                    .iter()
                    .find(|e| e.id == id)
                    .and_then(|e| e.ember)
            };
            let mark = piece
                .decoy
                .and_then(ember)
                .or_else(|| target.map(|i| flight[i].position));
            let from = piece.position;
            let (lifetime, radius, damage) = piece.step(dt, mark, flare)?;
            if let Some(id) = piece.decoy {
                // A diverted piece may hit only its light. Let an extinguished
                // decoy leave a coasting animation without awarding any points.
                let reached = ember(id).filter(|&p| {
                    contact(offset(from, p), offset(piece.position, p), radius).is_some()
                });
                if let Some(p) = reached {
                    bursts.push((piece.owner, p));
                    extinguished.push(id);
                    expired.push(index);
                } else if piece.age >= lifetime || piece.position[2] < -10. {
                    expired.push(index);
                }
                continue;
            }
            let team = self.pilots[piece.owner].team;
            let impact = self
                .pilots
                .iter()
                .enumerate()
                .filter(|(_, p)| p.health > 0 && p.team != team)
                .filter_map(|(j, p)| {
                    let pos = flight[j].position;
                    let start = offset(from, p.last.unwrap_or(pos));
                    let end = offset(piece.position, pos);
                    contact(start, end, radius).map(|t| (j, t, start, end))
                })
                .min_by(|a, b| a.1.total_cmp(&b.1));
            if let Some((j, _, start, end)) = impact {
                let ab = offset(end, start);
                let u = (-dot(start, ab) / dot(ab, ab).max(1e-9)).clamp(0., 1.);
                let delta = add(start, ab.map(|v| v * u));
                let mark = Mark::project(flight[j], delta, [start, end], piece.id, piece.missile)?;
                hits.push(Hit {
                    plane: j,
                    mark,
                    points: damage,
                    rocket: piece.missile,
                });
            } else if piece.missile && (piece.age >= lifetime || piece.position[2] < -10.) {
                bursts.push((piece.owner, piece.position));
            }
            if piece.age >= lifetime || impact.is_some() || piece.position[2] < -10. {
                expired.push(index);
            }
        }
        if !extinguished.is_empty() {
            self.events.retain(|e| !extinguished.contains(&e.id));
        }
        for i in expired.into_iter().rev() {
            self.shots.swap_remove(i);
        }
        for hit in hits {
            let plane = flight[hit.plane];
            self.apply_hit(hit, plane, dt);
        }
        for (i, position) in bursts {
            self.event("burst", i, position, [0.; 3], None);
        }
        Ok(())
    }
}

#[test]
fn segment_crossing_uses_first_contact() {
    assert_eq!(contact([-100., 0., 0.], [100., 0., 0.], 20.), Some(0.4));
    assert_eq!(contact([-100., 25., 0.], [100., 25., 0.], 20.), None);
    assert_eq!(contact([3.; 3], [3.; 3], 20.), Some(0.));
    assert_eq!(contact([100.; 3], [100.; 3], 20.), None);
}
