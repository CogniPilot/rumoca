//! Adapt committed observations to the shared flight display models.
#[allow(dead_code, non_snake_case, unused_variables)]
mod director {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/traffic/generated/director.rs"
    ));
}

#[allow(dead_code, non_snake_case, unused_variables)]
mod report {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/traffic/generated/report.rs"
    ));
}

use crate::traffic::arena::{Arena, Pilot};
#[cfg(all(feature = "browser", target_arch = "wasm32"))]
use wasm_bindgen::prelude::*;

#[derive(Default)]
#[cfg_attr(all(feature = "browser", target_arch = "wasm32"), wasm_bindgen)]
pub struct Director {
    focus: usize,
    since: Option<f64>,
    selected: bool,
    loss: bool,
}

#[cfg_attr(all(feature = "browser", target_arch = "wasm32"), wasm_bindgen)]
impl Director {
    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    #[wasm_bindgen(constructor)]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn showing_loss(&self) -> bool {
        self.loss
    }

    pub fn since(&self) -> Option<f64> {
        self.since
    }

    pub fn choose(&mut self, arena: &Arena, requested: Option<usize>) -> usize {
        let pilots = arena.pilots();
        if self.focus >= pilots.len() {
            *self = Self::default();
        }
        let elapsed = arena.elapsed();
        let request = requested.filter(|&i| pilots.get(i).is_some_and(|p| p.health > 0));
        let next = (1..pilots.len())
            .map(|offset| (self.focus + offset) % pilots.len())
            .find(|&i| pilots[i].health > 0);
        let inputs = [
            f64::from(self.selected),
            f64::from(self.since.is_some()),
            f64::from(self.loss),
            elapsed - self.since.unwrap_or(elapsed),
            f64::from(pilots[self.focus].health),
            f64::from(arena.winner().is_some()),
            f64::from(request.is_some()),
            f64::from(next.is_some()),
        ];
        let mut y = [0.; director::Y_LEN];
        director::refresh_algebraics(elapsed, &mut y, &inputs).expect("FlightDirector inputs");
        let flag = |key| y[director::y_slot(key).expect("FlightDirector output")] > 0.;
        self.selected = flag("manual");
        self.loss = flag("showingLoss");
        if !flag("active") {
            self.since = None;
        } else if flag("restart") {
            self.since = Some(elapsed);
        }
        self.focus = request
            .or_else(|| next.filter(|_| flag("advance")))
            .unwrap_or(self.focus);
        self.focus
    }
}

#[derive(Clone, Copy, Default)]
pub struct RadioSample {
    pub health: u8,
    pub engine: u8,
    pub incoming: bool,
    pub departing: bool,
    pub tracking: bool,
    pub firing: bool,
    pub contact: bool,
    pub terrain: bool,
}

impl RadioSample {
    pub fn read(p: &Pilot, terrain: bool) -> Self {
        let contact = super::radio::RadioContact {
            lock: p.lock,
            missiles: p.missiles.into(),
            flash: p.flash,
        }
        .project();
        Self {
            health: p.health,
            engine: p.components[5],
            incoming: p.defense.incoming,
            departing: p.phase == "Departing",
            tracking: contact.tracking > 0.,
            firing: contact.firing > 0.,
            contact: p.target.is_some(),
            terrain,
        }
    }

    /// Emit the pilot's own calls and indicate whether another seat should reply.
    pub fn report(self, before: Self, mut say: impl FnMut(&'static str)) -> bool {
        let inputs = [
            f64::from(self.health),
            f64::from(before.health),
            f64::from(self.engine),
            f64::from(self.incoming),
            f64::from(before.incoming),
            f64::from(self.departing),
            f64::from(before.departing),
            f64::from(self.tracking),
            f64::from(before.tracking),
            f64::from(self.firing),
            f64::from(before.firing),
            f64::from(self.contact),
            f64::from(before.contact),
            f64::from(self.terrain),
            f64::from(before.terrain),
        ];
        let mut y = [0.; report::Y_LEN];
        report::refresh_algebraics(0., &mut y, &inputs).expect("FlightReport inputs");
        let flag = |key| y[report::y_slot(key).expect("FlightReport output")] > 0.;
        for name in [
            "hit", "fire", "incoming", "clear", "airborne", "tracking", "guns", "contact",
        ] {
            if flag(name) {
                say(name);
            }
        }
        flag("closeCall")
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::traffic::arena::Aircraft;

    #[test]
    fn follow_a_loss_then_cut_to_the_survivor() {
        let mut director = Director::default();
        let mut arena = Arena::new(&[1, 2], true).unwrap();
        let mut planes = [Aircraft::default(); 2];
        planes[0].crashed = true;
        planes[1].height = 700.;
        planes[1].position = [0., 1800., 700.];
        arena.advance(0.04, &planes).unwrap();
        assert_eq!(director.choose(&arena, None), 0);
        assert_eq!(director.since(), Some(0.04));
        for _ in 0..91 {
            arena.advance(0.04, &planes).unwrap();
        }
        assert_eq!(director.choose(&arena, None), 1);
        assert_eq!(director.since(), Some(arena.elapsed()));
        assert_eq!(director.choose(&arena, Some(1)), 1);
        assert_eq!(director.since(), None);
    }

    #[test]
    fn an_impact_suppresses_the_clear_call() {
        let previous = RadioSample {
            health: 96,
            incoming: true,
            ..Default::default()
        };
        for (health, engine, expected) in [(78, 34, "fire"), (78, 35, "hit"), (96, 35, "clear")] {
            let sample = RadioSample {
                health,
                engine,
                ..Default::default()
            };
            let mut calls = Vec::new();
            assert!(!sample.report(previous, |name| calls.push(name)));
            assert_eq!(calls, [expected]);
        }
    }
}
