//! Optional arcade decoys. These are finite pickups with a cooldown and
//! time-limited game effects. There is no physical sensor model.
use super::{Aircraft, Arena, offset};
use serde::Serialize;

#[derive(Clone, Default, Serialize)]
pub struct Defense {
    pub chaff: u8,
    pub flares: u8,
    pub incoming: bool,
    pub tracked: bool,
    pub masked: f64,
    pub burning: f64,
    #[serde(skip)]
    flare_wait: f64,
    #[serde(skip)]
    chaff_wait: f64,
    #[serde(skip)]
    tracking_time: f64,
    #[serde(skip)]
    held: [bool; 2],
}

impl Defense {
    pub fn new(armed: bool) -> Self {
        Self {
            chaff: if armed { 3 } else { 0 },
            flares: if armed { 4 } else { 0 },
            ..Self::default()
        }
    }
    fn choose(
        &mut self,
        p: Aircraft,
        dt: f64,
        inbound: bool,
        tracked: bool,
        ready: bool,
    ) -> [Option<&'static str>; 2] {
        self.tracked = tracked;
        self.incoming = inbound;
        self.masked = (self.masked - dt).max(0.);
        self.burning = (self.burning - dt).max(0.);
        self.flare_wait = (self.flare_wait - dt).max(0.);
        self.chaff_wait = (self.chaff_wait - dt).max(0.);
        self.tracking_time = if tracked && !p.manual {
            self.tracking_time + dt
        } else {
            0.
        };
        let flare = if p.manual {
            p.flare && !self.held[0]
        } else {
            ready
        };
        let chaff = if p.manual {
            p.chaff && !self.held[1]
        } else {
            !inbound && self.tracking_time > 0.48
        };
        self.held = [p.flare, p.chaff];
        if p.height < 15. || (!p.manual && self.flare_wait.max(self.chaff_wait) > 0.) {
            return [None; 2];
        }
        let mut released = [None; 2];
        if flare && self.flares > 0 && self.flare_wait == 0. {
            self.flares -= 1;
            self.burning = 1.3;
            self.flare_wait = 3.2;
            released[0] = Some("flares");
        }
        if chaff && self.chaff > 0 && self.chaff_wait == 0. {
            self.chaff -= 1;
            self.masked = 1.15;
            self.chaff_wait = 2.6;
            released[1] = Some("chaff");
        }
        released
    }
}

impl Arena {
    fn move_flares(&mut self) {
        // The visible light and the game marker share a single sampled position.
        for e in self.events.iter_mut().filter(|e| e.kind == "flares") {
            let sample = crate::traffic::effects::particle_motion(
                5.,
                self.elapsed - e.time,
                e.id as f64,
                1.,
            );
            e.ember = Some(std::array::from_fn(|k| {
                e.position[k] + sample[3 + k] as f64 + e.velocity[k] * sample[6] as f64
            }));
        }
    }

    pub(super) fn respond(&mut self, dt: f64, flight: &[Aircraft]) {
        for (i, &plane) in flight.iter().enumerate() {
            if self.pilots[i].health == 0 {
                continue;
            }
            let tracked = self.pilots.iter().any(|p| {
                p.health > 0
                    && p.target == Some(i)
                    && p.lock > 0.36
                    && p.missiles > 0
                    && p.rack_wait < 1.
            });
            let mut inbound = false;
            let mut ready = false;
            for s in self.shots.iter().filter(|s| s.target == Some(i)) {
                inbound = true;
                ready |= s.age >= 0.44;
            }
            let defense = &mut self.pilots[i].defense;
            let action = defense.choose(plane, dt, inbound, tracked, ready);
            for name in action.into_iter().flatten() {
                let velocity = offset(
                    plane.position,
                    self.pilots[i].last.unwrap_or(plane.position),
                )
                .map(|v| v / dt);
                self.event(name, i, plane.attachment([-3.3, 0., -0.53]), velocity, None);
            }
        }
        self.move_flares();
    }
}
