// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Prespecify workloads, pairings and independent sampling units.

use super::{Args, Engine, Method, Robot, Scale};
use anyhow::{Result, ensure};
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;

const PPO_SEEDS: &[u64] = &[101, 203, 307, 409, 503, 607, 709, 811];
const ROBOTS: &[Robot] = &[Robot::Agibot, Robot::G1, Robot::Microduck];
const METHODS: &[Method] = &[Method::Ppo, Method::NablaPo];

impl Robot {
    pub(super) fn label(self) -> &'static str {
        match self {
            Self::Agibot => "AgiBot A3 Ultra",
            Self::G1 => "Unitree G1",
            Self::Microduck => "MicroDuck",
        }
    }
    fn batch(self) -> usize {
        if self == Self::G1 { 4096 } else { 8192 }
    }
}

impl Method {
    pub(super) fn label(self) -> &'static str {
        match self {
            Self::Ppo => "PPO",
            Self::NablaPo => "∇PO",
        }
    }
}

impl Engine {
    pub(super) fn label(self) -> &'static str {
        match self {
            Self::Rumoca => "Rumoca",
            Self::Warp => "MuJoCo Warp",
            Self::Nabla => "NablaEngine",
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub(super) struct Case {
    pub(super) robot: Robot,
    pub(super) method: Method,
    pub(super) engines: Vec<Engine>,
    pub(super) worlds: usize,
    pub(super) seeds: Vec<u64>,
}

impl Case {
    pub(super) fn id(&self) -> String {
        let task = format!("{:?}-{:?}-{}", self.robot, self.method, self.worlds);
        let name = if self.method == Method::NablaPo {
            format!("{task}-{:?}-seed{}", self.engines[0], self.seeds[0])
        } else {
            task
        };
        name.to_ascii_lowercase()
    }

    pub(super) fn decisions(&self, smoke: bool) -> u64 {
        match (self.method, self.robot) {
            (Method::Ppo, Robot::Agibot) => 2 * 24,
            (Method::Ppo, Robot::G1) => 6 * 24,
            (Method::Ppo, Robot::Microduck) => 6,
            (Method::NablaPo, Robot::Microduck) => {
                if smoke {
                    3 * 8
                } else {
                    600 * 8
                }
            }
            (Method::NablaPo, _) if smoke => 3 * 64,
            (Method::NablaPo, _) => 600 * 64,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub(super) struct Gap {
    pub(super) robot: Robot,
    pub(super) method: Method,
    pub(super) engine: Engine,
    pub(super) reason: String,
}

fn unavailable(robot: Robot, method: Method, engine: Engine) -> Option<&'static str> {
    use Engine::*;
    use Method::*;
    use Robot::*;
    match (robot, method, engine) {
        (G1, Ppo, Warp) => {
            Some("G1 contact and velocity parity check failed. No validated PPO pair.")
        }
        (Microduck, Ppo, Nabla) => {
            Some("Different actuator count and foot contacts in the reference fixture.")
        }
        (Agibot, Ppo, Nabla) => Some("No validated matching A3 SONIC deployment."),
        (_, NablaPo, Warp) => {
            Some("No validated simulator pullback for the pinned stock Warp deployment.")
        }
        _ => None,
    }
}

/// The native carry trainer samples eligible frames uniformly. Historical
/// studies left NablaPO on its adaptive bin curriculum.
#[derive(Clone, Copy, Debug, Default, Serialize, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub(super) enum CarryResets {
    #[default]
    Legacy,
    UniformValidFrames,
}

impl CarryResets {
    fn is_legacy(&self) -> bool {
        *self == Self::Legacy
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub(super) struct Plan {
    pub(super) smoke: bool,
    pub(super) native_only: bool,
    pub(super) mapped_replay: bool,
    #[serde(default, skip_serializing_if = "CarryResets::is_legacy")]
    pub(super) carry_resets: CarryResets,
    pub(super) cases: Vec<Case>,
    pub(super) gaps: Vec<Gap>,
}

fn carry_seeds(args: &Args) -> Result<Vec<u64>> {
    if args.smoke {
        return Ok(vec![0]);
    }
    if args.carry_seeds.is_empty() {
        return Ok(vec![0, 1, 2]);
    }
    let unique: BTreeSet<_> = args.carry_seeds.iter().collect();
    ensure!(
        unique.len() == args.carry_seeds.len(),
        "∇PO seeds must be distinct"
    );
    Ok(args.carry_seeds.iter().copied().map(u64::from).collect())
}

fn widths(args: &Args, robot: Robot, method: Method) -> Vec<usize> {
    let n = match method {
        Method::Ppo => robot.batch(),
        Method::NablaPo if robot == Robot::Microduck => args.carry_worlds.unwrap_or(512) as usize,
        Method::NablaPo => args.carry_worlds.unwrap_or(2560) as usize,
    };
    if args.smoke && args.scale.is_none() {
        return vec![1];
    }
    match args.scale.unwrap_or(Scale::Both) {
        Scale::One => vec![1],
        Scale::Batch => vec![n],
        Scale::Both => vec![1, n],
    }
}

impl Plan {
    pub(super) fn new(args: &Args) -> Result<Self> {
        let mut plan = Self {
            smoke: args.smoke,
            native_only: args.native_only,
            mapped_replay: args.mapped_replay,
            carry_resets: args.nabla.carry_resets,
            cases: vec![],
            gaps: vec![],
        };
        ensure!(
            args.carry_worlds.is_none()
                || args
                    .scale
                    .unwrap_or(if args.smoke { Scale::One } else { Scale::Both })
                    != Scale::One,
            "--carry-worlds needs a batched ∇PO run"
        );
        ensure!(
            args.method.is_empty()
                || args.method.contains(&Method::NablaPo)
                || (args.carry_worlds.is_none() && args.carry_seeds.is_empty()),
            "∇PO options require the ∇PO method"
        );
        ensure!(
            !args.mapped_replay
                || (args.scale == Some(Scale::Batch) && args.carry_worlds.is_some()),
            "--mapped-replay needs --scale batch and an explicit --carry-worlds value"
        );
        let carry = carry_seeds(args)?;
        let methods = METHODS.iter().copied().filter(|m| {
            (!args.native_only || *m == Method::NablaPo)
                && (args.method.is_empty() || args.method.contains(m))
        });
        for &robot in ROBOTS {
            if !args.robot.is_empty() && !args.robot.contains(&robot) {
                continue;
            }
            for method in methods.clone() {
                plan.add(args, robot, method, &carry);
            }
        }
        Ok(plan)
    }

    pub(super) fn uniform_carry(&mut self, args: &mut Args) {
        self.carry_resets = CarryResets::UniformValidFrames;
        args.nabla.carry_resets = self.carry_resets;
    }

    fn add(&mut self, args: &Args, robot: Robot, method: Method, carry: &[u64]) {
        let mut engines = Vec::new();
        for engine in [Engine::Rumoca, Engine::Warp, Engine::Nabla] {
            if self.native_only && engine != Engine::Rumoca {
                continue;
            }
            if self.native_only && robot == Robot::Microduck {
                self.gaps.push(Gap {
                    robot,
                    method,
                    engine,
                    reason: "MicroDuck requires the shared reference initialization and evaluator."
                        .into(),
                });
                continue;
            }
            if let Some(reason) = unavailable(robot, method, engine) {
                self.gaps.push(Gap {
                    robot,
                    method,
                    engine,
                    reason: reason.into(),
                });
            } else {
                engines.push(engine);
            }
        }
        let ppo_seeds = if self.smoke {
            vec![0]
        } else {
            PPO_SEEDS.to_vec()
        };
        for worlds in widths(args, robot, method) {
            if method == Method::Ppo {
                self.cases.push(Case {
                    robot,
                    method,
                    engines: engines.clone(),
                    worlds,
                    seeds: ppo_seeds.clone(),
                });
                continue;
            }
            self.alternate(carry, &engines, robot, method, worlds);
        }
    }

    fn alternate(
        &mut self,
        carry: &[u64],
        engines: &[Engine],
        robot: Robot,
        method: Method,
        worlds: usize,
    ) {
        for (i, &seed) in carry.iter().enumerate() {
            let mut order = engines.to_vec();
            if i % 2 == 0 {
                order.reverse();
            }
            self.cases.extend(order.into_iter().map(|engine| Case {
                robot,
                method,
                worlds,
                engines: vec![engine],
                seeds: vec![seed],
            }));
        }
    }

    pub(super) fn show(&self) {
        if self.smoke {
            println!("Smoke check only. Do not use these timings for a paper.");
        }
        if self.carry_resets == CarryResets::UniformValidFrames {
            println!("Carry resets sample valid clip frames uniformly on both engines.");
        }
        for case in &self.cases {
            println!(
                "{}  {:?}  {} decisions/world  seeds {:?}",
                case.id(),
                case.engines,
                case.decisions(self.smoke),
                case.seeds
            );
        }
        for gap in &self.gaps {
            println!(
                "Unmeasured  {}  {}  {}  {}",
                gap.robot.label(),
                gap.method.label(),
                gap.engine.label(),
                gap.reason
            );
        }
    }
}
