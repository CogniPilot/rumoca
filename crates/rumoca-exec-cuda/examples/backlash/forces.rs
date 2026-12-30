// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Copyright 2025 The Newton Developers.

//! Fixed-shape RNE and force launch sequence for the paired-hinge Velocity2
//! model. Adapted from MuJoCo Warp 3.8.1 io.py, forward.py and smooth.py.
//! All writable arrays belong to the caller, including cacc and cfrc_int.
//! A later postconstraint sensor pass may replace those two scratch arrays.

use super::bindings::{Arg, BRANCH_START, BRANCHES, Bindings, Launch, PARENT, Result};
use rumoca_exec_cuda::{CUmodule, CudaDriver, CudaGraphStage};
use std::path::Path;

const BLOCK: u32 = 256;
const DEPTH: usize = 6;
const STAGES: usize = 11 + DEPTH;

/// Warp enumerates a depth in body-ID order. Each level feeds the next
/// shallower one. The world-only level makes no scatter and can be omitted.
fn scatter_levels(parents: &[i32]) -> Result<[Vec<u32>; DEPTH]> {
    if parents != PARENT {
        return Err("expected the Velocity2 trunk, two leg chains and head chain".into());
    }
    let mut depth = [0; 17];
    let mut levels = [const { Vec::new() }; DEPTH];
    for body in 1..parents.len() {
        let d = depth[parents[body] as usize] + 1;
        depth[body] = d;
        levels[DEPTH - d].push(body as u32);
    }
    Ok(levels)
}

fn check_layout(driver: &CudaDriver, b: &Bindings) -> Result<[Vec<u32>; DEPTH]> {
    let levels = scatter_levels(&b.read_model_i32(driver, "body_parentid", &[17])?)?;
    // The free base occurs at the front of all three moving branches.
    // BacklashAcceleration assigns the first of those branches the base write.
    for (name, expected) in [
        ("body_branch_start", &BRANCH_START[..]),
        ("body_branches", &BRANCHES),
        (
            "body_dofadr",
            &[
                -1, -1, 0, 6, 8, 10, 12, 14, 16, 18, 20, 22, 24, 26, 28, 30, 32,
            ],
        ),
        (
            "body_dofnum",
            &[0, 0, 6, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2],
        ),
        (
            "body_rootid",
            &[0, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2],
        ),
    ] {
        if b.read_model_i32(driver, name, &[expected.len()])? != expected {
            return Err(format!("unexpected Velocity2 RNE layout: {name}").into());
        }
    }
    let dofs = b.read_model_i32(driver, "jnt_dofadr", &[29])?;
    let bodies = b.read_model_i32(driver, "dof_bodyid", &[34])?;
    let motors = b.read_model_i32(driver, "actuator_trnid", &[14, 2])?;
    check_transmissions(&dofs, &bodies, &motors)?;
    Ok(levels)
}

fn check_transmissions(dofs: &[i32], bodies: &[i32], motors: &[i32]) -> Result<()> {
    let expected = (0..14).flat_map(|m| [1 + 2 * m, -1]);
    let body_of_axis = (0..34).map(|i| if i < 6 { 2 } else { 3 + (i - 6) / 2 });
    if !dofs.iter().copied().eq(std::iter::once(0).chain(6..34))
        || !bodies.iter().copied().eq(body_of_axis)
        || !motors.iter().copied().eq(expected)
    {
        return Err("expected one motor per encoder hinge and no passive motors".into());
    }
    Ok(())
}

struct Plan<'a> {
    driver: &'a CudaDriver,
    module: CUmodule,
    b: &'a Bindings,
    jobs: Vec<Launch>,
}

impl Plan<'_> {
    fn push(
        &mut self,
        name: &str,
        width: u32,
        inputs: impl IntoIterator<Item = Arg>,
    ) -> Result<()> {
        let worlds = u32::try_from(self.b.worlds)?;
        let mut args = vec![Arg::Unsigned(worlds)];
        args.extend(inputs);
        let grid = (worlds * width).div_ceil(BLOCK);
        self.jobs.push(Launch::new(
            self.driver,
            self.module,
            name,
            grid,
            BLOCK,
            args,
        )?);
        Ok(())
    }

    fn bias(&mut self, levels: [Vec<u32>; DEPTH]) -> Result<()> {
        use Arg::{Address, Unsigned};
        let b = self.b;
        let n = b.worlds;
        let status = b.data_i32("status", &[1])?;
        let axis = |key| b.data(key, &[n, 34]);
        let body = |key| b.data(key, &[n, 17, 6]);
        let acc = body("cacc")?;
        let frc = body("cfrc_int")?;
        self.push(
            "BacklashDamping",
            29,
            [
                status,
                b.model_i32("jnt_dofadr", &[29])?,
                axis("qvel")?,
                b.model("dof_damping", &[n, 34])?,
                axis("qfrc_spring")?,
                axis("qfrc_damper")?,
            ]
            .map(Address),
        )?;
        self.push(
            "BacklashPassive",
            34,
            [
                status,
                axis("qfrc_spring")?,
                axis("qfrc_damper")?,
                axis("qfrc_passive")?,
            ]
            .map(Address),
        )?;
        self.push(
            "BacklashGravity",
            1,
            [status, b.model("gravity", &[1, 3])?, acc].map(Address),
        )?;
        self.push(
            "BacklashAcceleration",
            4,
            [
                status,
                b.model_i32("body_branches", &[BRANCHES.len()])?,
                b.model_i32("body_branch_start", &[BRANCH_START.len()])?,
                b.model_i32("body_dofadr", &[17])?,
                b.model_i32("body_dofnum", &[17])?,
                axis("qvel")?,
                b.data("cdof_dot", &[n, 34, 6])?,
                acc,
            ]
            .map(Address),
        )?;
        self.push(
            "BacklashWrench",
            17,
            [
                status,
                b.data("cinert", &[n, 17, 10])?,
                body("cvel")?,
                acc,
                frc,
            ]
            .map(Address),
        )?;
        let parent = b.model_i32("body_parentid", &[17])?;
        for level in levels {
            let width = level.len() as u32;
            self.push(
                "BacklashReduce",
                width,
                [
                    Address(parent),
                    Address(frc),
                    Unsigned(width),
                    Unsigned(level[0]),
                    Unsigned(level[1]),
                    Unsigned(*level.get(2).unwrap_or(&0)),
                ],
            )?;
        }
        self.push(
            "BacklashBias",
            34,
            [
                status,
                b.model_i32("dof_bodyid", &[34])?,
                b.data("cdof", &[n, 34, 6])?,
                frc,
                axis("qfrc_bias")?,
            ]
            .map(Address),
        )
    }

    fn assemble(&mut self) -> Result<()> {
        use Arg::Address;
        let b = self.b;
        let n = b.worlds;
        let status = b.data_i32("status", &[1])?;
        let axis = |key| b.data(key, &[n, 34]);
        let actuator = axis("qfrc_actuator")?;
        let force = b.data("actuator_force", &[n, 14])?;
        self.push(
            "BacklashMotors",
            14,
            [
                status,
                b.data("ctrl", &[n, 14])?,
                b.model("actuator_ctrlrange", &[1, 14, 2])?,
                b.model("actuator_gainprm", &[1, 14, 10])?,
                b.model("actuator_forcerange", &[1, 14, 2])?,
                force,
            ]
            .map(Address),
        )?;
        self.push("BacklashClear", 34, [Address(actuator)])?;
        self.push(
            "BacklashTransmit",
            14,
            [
                status,
                b.model_i32("actuator_trnid", &[14, 2])?,
                b.model_i32("jnt_dofadr", &[29])?,
                b.model("actuator_gear", &[1, 14, 6])?,
                force,
                actuator,
            ]
            .map(Address),
        )?;
        self.push(
            "BacklashSmooth",
            34,
            [
                status,
                axis("qfrc_passive")?,
                axis("qfrc_bias")?,
                actuator,
                axis("qfrc_applied")?,
                axis("qfrc_smooth")?,
            ]
            .map(Address),
        )?;
        self.push(
            "BacklashApply",
            34,
            [
                status,
                b.model_i32("body_parentid", &[17])?,
                b.model_i32("body_rootid", &[17])?,
                b.model_i32("dof_bodyid", &[34])?,
                b.data("cdof", &[n, 34, 6])?,
                b.data("xipos", &[n, 17, 3])?,
                b.data("subtree_com", &[n, 17, 3])?,
                b.data("xfrc_applied", &[n, 17, 6])?,
                axis("qfrc_smooth")?,
            ]
            .map(Address),
        )
    }
}

pub(crate) struct BacklashForces {
    jobs: [Launch; STAGES],
    order: [usize; STAGES],
}

impl BacklashForces {
    pub(crate) fn new(driver: &CudaDriver, cubin: &Path, b: &Bindings) -> Result<Self> {
        b.validate()?;
        let levels = check_layout(driver, b)?;
        let module = driver.load_cubin(cubin)?;
        let mut plan = Plan {
            driver,
            module,
            b,
            jobs: Vec::with_capacity(STAGES),
        };
        plan.bias(levels)?;
        plan.assemble()?;
        Ok(Self {
            jobs: plan
                .jobs
                .try_into()
                .map_err(|_| "incomplete Velocity2 force plan")?,
            order: std::array::from_fn(|i| i),
        })
    }

    pub(crate) fn stages(&self) -> [CudaGraphStage<'_>; STAGES] {
        std::array::from_fn(|i| self.jobs[i].stage(&self.order[i.saturating_sub(1)..i]))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn deepest_pair_precedes_five_sibling_reductions() {
        let levels = scatter_levels(&PARENT).unwrap();
        assert_eq!(
            levels,
            [
                vec![7, 16],
                vec![6, 11, 15],
                vec![5, 10, 14],
                vec![4, 9, 13],
                vec![3, 8, 12],
                vec![1, 2]
            ]
        );
        let mut swapped = PARENT;
        swapped[12] = 8;
        assert!(scatter_levels(&swapped).is_err());
    }

    #[test]
    fn each_motor_drives_only_its_active_hinge() {
        let mut motors: Vec<_> = (1..29).step_by(2).flat_map(|m| [m, -1]).collect();
        let dofs: Vec<_> = std::iter::once(0).chain(6..34).collect();
        let bodies: Vec<_> = [2; 6]
            .into_iter()
            .chain((3..=16).flat_map(|b| [b, b]))
            .collect();
        check_transmissions(&dofs, &bodies, &motors).unwrap();
        for wrong in [2, 3, -1, 29] {
            motors[0] = wrong;
            assert!(check_transmissions(&dofs, &bodies, &motors).is_err());
        }
    }
}
