//! Sample the Modelica flight tracker in the receding-horizon controllers and training host.
#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod model {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/tracking.rs"));
}

use crate::deck::{POLICY_ACTIONS as ACTIONS, POLICY_CONTROLLER, POLICY_FEATURES as FEATURES};
pub(super) type Command = [f64; ACTIONS];
pub(super) const PERIOD: f64 = model::DEFAULT_P[0];
const BLOCKS: usize = 3;
type Plan = [Command; BLOCKS];

#[derive(Clone, Copy, Default)]
pub(super) struct State {
    pub motion: [f64; 4],
    pub reference: Command,
    pub throttle: f64,
    pub gear: f64,
    pub drag: f64,
}

pub(super) struct Measurement([f64; model::Y_LEN]);

impl Measurement {
    fn get(&self, name: &str) -> f64 {
        self.0[model::y_slot(name).expect("FlightTracking output")]
    }

    pub fn features(&self) -> [f64; FEATURES] {
        let [b, g, s, bt, gt, st, p, d] = [
            "bankError",
            "pathError",
            "speedError",
            "bankTarget",
            "pathTarget",
            "speedTarget",
            "powerGap",
            "dragFraction",
        ]
        .map(|n| self.get(n));
        [1., b, g, s, bt, gt, st, p, d]
    }
    pub fn delta(&self) -> Command {
        ["rollDelta", "elevatorDelta", "throttleDelta"].map(|n| self.get(n))
    }
    pub fn cost(&self) -> f64 {
        self.get("cost")
    }
}

impl State {
    pub fn evaluate(&self, a: Command) -> Measurement {
        let mut p = model::DEFAULT_P;
        let mut y = [0.; model::Y_LEN];
        let [bank, gamma, speed, power] = self.motion;
        let [bank_ref, gamma_ref, speed_ref] = self.reference;
        for (name, value) in [
            ("bank", bank),
            ("gamma", gamma),
            ("speed", speed),
            ("power", power),
            ("bankRef", bank_ref),
            ("gammaRef", gamma_ref),
            ("speedRef", speed_ref),
            ("throttle", self.throttle),
            ("gear", self.gear),
            ("airbrake", self.drag),
            ("rollAction", a[0]),
            ("pathAction", a[1]),
            ("powerAction", a[2]),
        ] {
            p[model::p_slot(name).expect("FlightTracking input")] = value;
        }
        model::refresh_algebraics(0., &mut y, &p).expect("algebraic flight tracker");
        Measurement(y)
    }

    // Direct single shooting with three successively longer constant control blocks.
    fn objective(mut self, plan: &Plan, mut previous: Command) -> f64 {
        let mut cost = 0.;
        for (&a, duration) in plan.iter().zip([1, 3, 6]) {
            cost += 0.18
                * a.into_iter()
                    .zip(previous)
                    .map(|(u, v)| (u - v).powi(2))
                    .sum::<f64>();
            for _ in 0..duration {
                let result = self.evaluate(a);
                cost += result.cost();
                self.motion =
                    ["nextBank", "nextGamma", "nextSpeed", "nextPower"].map(|k| result.get(k));
            }
            previous = a;
        }
        cost + 2. * self.evaluate([0.; ACTIONS]).cost()
    }
}

#[derive(Clone)]
pub(super) enum Law {
    Pi,
    Nmpc,
    Mppi,
    Policy([f64; ACTIONS * FEATURES]),
    Exercise(Command),
}

impl Law {
    pub fn load(kind: &str, weights: &[f64]) -> Result<Self, String> {
        match kind {
            "pi" if weights.is_empty() => Ok(Self::Pi),
            "nmpc" if weights.is_empty() => Ok(Self::Nmpc),
            "mppi" if weights.is_empty() => Ok(Self::Mppi),
            POLICY_CONTROLLER if weights.iter().all(|w| w.is_finite()) => {
                Ok(Self::Policy(weights.try_into().map_err(|_| {
                    format!("Expected {ACTIONS} × {FEATURES} F-16 policy weights")
                })?))
            }
            _ => Err("Unknown flight controller or incompatible policy".into()),
        }
    }
}

#[derive(Clone)]
pub(super) struct Planner {
    pub law: Law,
    plan: Plan,
    previous: Command,
    seed: u64,
    remaining: f64,
}
impl Default for Planner {
    fn default() -> Self {
        Self {
            law: Law::Pi,
            plan: [[0.; ACTIONS]; BLOCKS],
            previous: [0.; ACTIONS],
            seed: 58429,
            remaining: 0.,
        }
    }
}
impl Planner {
    pub fn reset(&mut self) {
        *self = Self {
            law: self.law.clone(),
            ..Self::default()
        };
    }
    pub fn correction(&mut self, dt: f64, state: State) -> Command {
        if matches!(self.law, Law::Pi) {
            return [0.; ACTIONS];
        }
        if let Law::Exercise(action) = self.law {
            return state.evaluate(action).delta();
        }
        if self.remaining <= 1e-8 {
            self.previous = match &self.law {
                Law::Nmpc => self.solve(state),
                Law::Mppi => self.sample(state),
                Law::Policy(weights) => {
                    let features = state.evaluate([0.; ACTIONS]).features();
                    std::array::from_fn(|i| {
                        weights[i * FEATURES..(i + 1) * FEATURES]
                            .iter()
                            .zip(features)
                            .map(|(w, x)| w * x)
                            .sum::<f64>()
                            .tanh()
                    })
                }
                _ => [0.; ACTIONS],
            };
            self.remaining += PERIOD;
            self.plan = [self.plan[1], self.plan[2], self.plan[2]];
        }
        self.remaining -= dt;
        state.evaluate(self.previous).delta()
    }
    fn solve(&mut self, state: State) -> Command {
        // Bounded coordinate search of the nonlinear trajectory cost.
        let mut best = state.objective(&self.plan, self.previous);
        for step in [0.5, 0.25, 0.125, 0.0625] {
            for b in 0..BLOCKS {
                for j in 0..ACTIONS {
                    let center = self.plan;
                    for delta in [-step, step] {
                        let mut trial = center;
                        trial[b][j] = (trial[b][j] + delta).clamp(-1., 1.);
                        let cost = state.objective(&trial, self.previous);
                        if cost < best {
                            best = cost;
                            self.plan = trial;
                        }
                    }
                }
            }
        }
        self.plan[0]
    }
    fn uniform(&mut self) -> f64 {
        self.seed = self.seed.wrapping_mul(6364136223846793005).wrapping_add(1);
        ((self.seed >> 11) as f64 + 0.5) / (1u64 << 53) as f64
    }
    fn gaussian(&mut self) -> f64 {
        (-2. * self.uniform().ln()).sqrt() * (std::f64::consts::TAU * self.uniform()).cos()
    }
    fn sample(&mut self, state: State) -> Command {
        const SIGMA: f64 = 0.38;
        const TEMP: f64 = 0.14;
        let mut trials = [([[0.; ACTIONS]; BLOCKS], 0.); 64];
        let mut best = f64::INFINITY;
        for pair in trials.chunks_exact_mut(2) {
            let noise: Plan =
                std::array::from_fn(|_| std::array::from_fn(|_| SIGMA * self.gaussian()));
            for ((trial, cost), sign) in pair.iter_mut().zip([-1., 1.]) {
                let mut penalty = 0.;
                for b in 0..BLOCKS {
                    for j in 0..ACTIONS {
                        let eps = noise[b][j] * sign;
                        let u = self.plan[b][j];
                        trial[b][j] = (u + eps).clamp(-1., 1.);
                        penalty += u * eps;
                    }
                }
                *cost = state.objective(trial, self.previous) + TEMP * penalty / (SIGMA * SIGMA);
                best = best.min(*cost);
            }
        }
        let mut sum = 0.;
        self.plan = [[0.; ACTIONS]; BLOCKS];
        for (trial, cost) in trials {
            let weight = ((best - cost) / TEMP).exp();
            sum += weight;
            for (u, v) in self
                .plan
                .iter_mut()
                .flatten()
                .zip(trial.into_iter().flatten())
            {
                *u += weight * v;
            }
        }
        for u in self.plan.iter_mut().flatten() {
            *u /= sum;
        }
        self.plan[0]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn checked_tracking_policy_requires_the_authored_matrix() {
        let mut weights = [0.; ACTIONS * FEATURES];
        assert!(Law::load(POLICY_CONTROLLER, &weights).is_ok());
        assert!(Law::load(POLICY_CONTROLLER, &weights[1..]).is_err());
        assert!(Law::load("pi", &weights).is_err());
        weights[0] = f64::NAN;
        assert!(Law::load(POLICY_CONTROLLER, &weights).is_err());
    }
}
