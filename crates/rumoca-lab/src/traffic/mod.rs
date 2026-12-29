//! The circuit pilot is a sampled component. Its actuator commands replace the
//! pilot input port of the same aircraft session used for manual control.
#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod pilot {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/pilot.rs"));
}
pub mod arena;
pub mod effects;
pub mod formation;
mod predict;
use crate::{Panel, chart};
use predict::{Command, Law, Planner, State};

#[derive(Clone)]
pub struct Circuit {
    runway: [f64; 5],
    datum: Option<f64>,
    stage: usize,
    calls: f64,
    elapsed: f64,
    trim: [f64; 2],
    planner: Planner,
    exercise: Option<Command>,
    outputs: [f64; pilot::Y_LEN],
}
pub const LEGS: [&str; 14] = [
    "Starting",
    "Takeoff",
    "Climb",
    "Crosswind",
    "Downwind",
    "Base",
    "High pass",
    "Deceleration",
    "Crosswind",
    "Downwind",
    "Base",
    "Final",
    "Rollout",
    "Parked",
];

impl Circuit {
    pub fn new(world: &str, runway: &str) -> Result<Self, String> {
        let runway = chart::layer(world)
            .and_then(|field| field.runways.iter().find(|r| r.ends[0] == runway))
            .ok_or_else(|| format!("No runway {runway} for {world}"))?
            .pavement;
        Ok(Self {
            runway,
            datum: None,
            stage: 0,
            calls: 0.,
            elapsed: 0.,
            trim: [0.; 2],
            exercise: None,
            planner: Planner::default(),
            outputs: [0.; pilot::Y_LEN],
        })
    }
    pub fn reset(&mut self) {
        self.planner.reset();
        self.stage = if self.exercise.is_some() { 2 } else { 0 };
        self.datum = None;
        self.elapsed = 0.;
        self.calls = 0.;
        self.trim = [0.; 2];
        self.outputs.fill(0.);
    }
    pub fn configure(&mut self, kind: &str, weights: &[f64]) -> Result<(), String> {
        self.planner.law = Law::load(kind, weights)?;
        self.exercise = None;
        self.reset();
        Ok(())
    }
    /// Change the airborne reference without losing integrators or the controller's plan.
    pub fn follow(&mut self, reference: &[f64]) -> Result<(), String> {
        let &[bank, path, speed] = reference else {
            return Err("Expected bank, path, speed".into());
        };
        if !(-1.35..=1.35).contains(&bank)
            || !(-0.25..=0.25).contains(&path)
            || !(80.0..=360.0).contains(&speed)
        {
            return Err("Invalid tracking exercise".into());
        }
        self.exercise = Some([bank, path, speed]);
        if self.stage != 2 {
            self.reset();
        }
        Ok(())
    }
    pub fn exercise(&mut self, reference: &[f64]) -> Result<(), String> {
        self.follow(reference)?;
        self.planner.law = Law::Exercise([0.; 3]);
        self.reset();
        Ok(())
    }
    pub fn apply(&mut self, actions: &[f64]) -> Result<(), String> {
        if !matches!(self.planner.law, Law::Exercise(_))
            || !actions.iter().all(|a| (-1.0..=1.0).contains(a))
        {
            return Err("Invalid training action".into());
        }
        self.planner.law = Law::Exercise(
            actions
                .try_into()
                .map_err(|_| "Expected three training actions")?,
        );
        Ok(())
    }
    pub fn observation(&self, read: impl Fn(&str) -> f64) -> Vec<f64> {
        let command = match self.planner.law {
            Law::Exercise(a) => a,
            _ => [0.; 3],
        };
        let result = self.state(&read).evaluate(command);
        let mut row = result.features().to_vec();
        row.push(1. - result.cost());
        row
    }
    fn state(&self, read: &impl Fn(&str) -> f64) -> State {
        State {
            motion: [
                read("hudBank"),
                read("flightPathAngle"),
                read("airspeed"),
                read("exhaustPower"),
            ],
            reference: self.exercise.unwrap_or_else(|| {
                [
                    self.value("targetBank"),
                    self.value("targetPath"),
                    self.value("targetSpeed"),
                ]
            }),
            throttle: self.value("throttle"),
            gear: self.value("gear"),
            drag: self.value("drag"),
        }
    }
    pub fn phase(&self) -> &'static str {
        LEGS[self.stage]
    }
    pub fn stage(&self) -> usize {
        self.stage
    }
    pub fn value(&self, name: &str) -> f64 {
        self.outputs[pilot::y_slot(name).expect("CircuitPilot output")]
    }
    pub fn sample(
        &mut self,
        dt: f64,
        pos: [f64; 3],
        read: impl Fn(&str) -> f64,
        inputs: &mut [(String, f64)],
    ) -> Result<(), String> {
        let [x, y, z] = pos;
        let [east, north, yaw, _, _] = self.runway;
        let (s, c) = yaw.sin_cos();
        let dx = x - east;
        let dy = y - north;
        let datum = *self
            .datum
            .get_or_insert_with(|| z - read("heightAboveAirport"));
        let mut u = pilot::DEFAULT_P;
        let mut put = |name: &str, v: f64| u[pilot::p_slot(name).expect("CircuitPilot input")] = v;
        put("leg", self.stage as f64);
        put("elapsed", self.elapsed);
        put("along", c * dx + s * dy);
        put("crossTrack", s * dx - c * dy);
        put("altitude", z - datum);
        put("height", read("heightAboveAirport"));
        put("speed", read("airspeed"));
        put("bank", read("hudBank"));
        put(
            "course",
            read("hudHeading").to_radians() + yaw - std::f64::consts::FRAC_PI_2,
        );
        put("pitch", read("hudPitch").to_radians());
        put("gamma", read("flightPathAngle"));
        put("alpha", read("angleOfAttack"));
        put("mainLoad", read("mainWheelLoad"));
        let [bank_ref, gamma_ref, speed_ref] = self.exercise.unwrap_or_default();
        put("exercise", f64::from(self.exercise.is_some()));
        put("bankRef", bank_ref);
        put("gammaRef", gamma_ref);
        put("speedRef", speed_ref);
        put("pitchTrim", self.trim[0]);
        put("powerTrim", self.trim[1]);
        pilot::refresh_algebraics(0., &mut self.outputs, &u)
            .map_err(|_| "Invalid circuit pilot state")?;
        if self.elapsed > 3. {
            self.calls = match self.stage {
                0 => 1.,
                11 if c * dx + s * dy > -3000. => 3.,
                11 => 2.,
                _ => self.calls,
            };
        }
        let mut correction = [0.; 3];
        if (2..=11).contains(&self.stage) && dt > 0. {
            let state = self.state(&read);
            let scale = if self.exercise.is_some() {
                1.
            } else {
                ((read("heightAboveAirport") - 14.) / 65.).clamp(0., 1.)
            };
            correction = self.planner.correction(dt, state).map(|a| a * scale);
        }
        self.controls(inputs, correction);
        self.trim[0] += dt * self.value("trimRate");
        self.trim[1] += dt * self.value("powerRate");
        let next = self.value("nextLeg") as usize;
        if next != self.stage {
            self.stage = next;
            self.elapsed = 0.;
        } else {
            self.elapsed += dt;
        }
        Ok(())
    }
    fn controls(&self, inputs: &mut [(String, f64)], delta: Command) {
        for (name, value) in inputs {
            *value = match name.as_str() {
                "aileronCommand" => (self.value("roll") + delta[0]).clamp(-0.26, 0.26),
                "elevatorCommand" => (self.value("elevator") + delta[1]).clamp(-0.26, 0.22),
                "rudderCommand" => self.value("rudder"),
                "engineCutoffCommand" => self.value("engineCutoff"),
                "gearCommand" => self.value("gear"),
                "brakeCommand" => self.value("brakes"),
                "speedBrakeCommand" => self.value("drag"),
                "towerRequest" => self.calls,
                "throttle" => (self.value("throttle") + delta[2]).clamp(0., 1.),
                _ => continue,
            };
        }
    }
    pub fn step(
        &mut self,
        dt: f64,
        pos: [f64; 3],
        panel: &Panel,
        values: &[f64],
        inputs: &mut [(String, f64)],
    ) -> Result<(), String> {
        self.sample(
            dt,
            pos,
            |name| {
                panel
                    .readouts
                    .iter()
                    .position(|r| r.output_name == name)
                    .and_then(|i| values.get(i).copied())
                    .unwrap_or_default()
            },
            inputs,
        )
    }
}
