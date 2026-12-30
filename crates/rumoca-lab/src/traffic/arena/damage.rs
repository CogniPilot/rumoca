//! Health and visual events for the optional arcade game. Damage allocation
//! is a game rule. The component order follows Flight.hitDamage.
use super::{Aircraft, Arena, Point, dot, offset};
use serde::Serialize;

#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod impact {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/impact.rs"));
}

const ENGINE: usize = 5;
const TANK: usize = 6;

#[derive(Clone, Copy, Serialize)]
pub struct Mark {
    pub part: usize,
    pub location: Point,
    /// Swept segment in local forward, left, up coordinates for a surface decal.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub path: Option<[Point; 2]>,
    pub size: f64,
    pub normal: Point,
    pub rotation: f64,
    #[serde(skip)]
    pub loss: u8,
}

#[derive(Clone, Serialize)]
pub struct Event {
    pub id: u32,
    pub time: f64,
    pub kind: &'static str,
    pub plane: usize,
    pub position: Point,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ember: Option<Point>,
    pub part: Option<usize>,
    pub velocity: Point,
}

pub(super) struct Hit {
    pub plane: usize,
    pub mark: Mark,
    pub points: u8,
    pub rocket: bool,
}

impl Mark {
    pub(super) fn project(
        plane: Aircraft,
        delta: Point,
        segment: [Point; 2],
        id: u32,
        rocket: bool,
    ) -> Result<Self, &'static str> {
        let local = |axis, at| dot(offset(plane.attachment(axis), plane.position), at);
        let left = [0., 1., 0.];
        let up = [0., 0., 1.];
        let frame = |at| [[1., 0., 0.], left, up].map(|axis| local(axis, at));
        let [x, y, z] = frame(delta);
        let from = frame(segment[0]);
        let inputs = [x, y, z, from[1], from[2], f64::from(id), f64::from(rocket)];
        let mut y = [0.; impact::Y_LEN];
        impact::refresh_algebraics(0., &mut y, &inputs).map_err(|_| "Invalid game impact")?;
        let get = |name| y[impact::y_slot(name).expect("ArcadeImpact output")];
        Ok(Self {
            part: get("part") as usize,
            location: ["x", "y", "z"].map(get),
            path: (!rocket).then(|| [from, frame(segment[1])]),
            normal: [0., get("normalLeft"), get("normalUp")],
            rotation: get("rotation"),
            size: get("size"),
            loss: get("loss") as u8,
        })
    }
}

impl Arena {
    pub(super) fn event(
        &mut self,
        kind: &'static str,
        plane: usize,
        position: Point,
        velocity: Point,
        part: Option<usize>,
    ) {
        self.event_id += 1;
        self.events.push(Event {
            id: self.event_id,
            time: self.elapsed,
            kind,
            ember: None,
            plane,
            position,
            velocity,
            part,
        });
    }

    pub(super) fn apply_hit(&mut self, hit: Hit, plane: Aircraft, dt: f64) {
        let Hit {
            plane: i,
            mark,
            points,
            rocket,
        } = hit;
        let pilot = &mut self.pilots[i];
        let part = mark.part;
        let alive = pilot.health > 0;
        let before = pilot.components[part];
        let velocity =
            offset(plane.position, pilot.last.unwrap_or(plane.position)).map(|v| v / dt.max(0.001));
        if !alive {
            return;
        }
        pilot.hit = 0.32;
        pilot.health = pilot.health.saturating_sub(points);
        if before > 0 {
            pilot.components[part] = before.saturating_sub(mark.loss);
            if pilot.holes.len() < 40 {
                pilot.holes.push(mark);
            }
        }
        let broken = before > 0 && pilot.components[part] == 0;
        if broken && part < 2 {
            pilot.rack &= if part == 0 { 0b101010 } else { 0b010101 };
            pilot.missiles = pilot.rack.count_ones() as u8;
        }
        if broken && part == TANK {
            pilot.health = 0;
        }
        let destroyed = pilot.health == 0;
        let at = plane.attachment(mark.location);
        self.event(
            if rocket { "burst" } else { "spark" },
            i,
            at,
            velocity,
            Some(part),
        );
        if broken && part < ENGINE {
            self.event("detach", i, plane.position, velocity, Some(part));
        }
        if destroyed {
            self.event(
                if broken && part == TANK {
                    "fuel"
                } else {
                    "out"
                },
                i,
                plane.position,
                velocity,
                None,
            );
        }
    }
}
