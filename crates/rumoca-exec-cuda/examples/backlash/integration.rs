// SPDX-License-Identifier: Apache-2.0
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.

//! Velocity2 implicit-fast integration, adapted from MuJoCo Warp 3.8.1
//! derivative.py and forward.py. The calling bridge checks the absence of
//! actuator velocity feedback, tendons, fluid and polynomial damping.

use super::bindings::{Arg, Bindings, Launch, Result};
use super::inertia::{BacklashInertia, CELLS, DOFS};
use rumoca_exec_cuda::{CUdeviceptr, CudaDriver, CudaGraphStage};
use std::path::Path;

const JOINTS: usize = DOFS - 5;
const BLOCK: u32 = 256;

fn check_joints(types: &[i32], positions: &[i32], rates: &[i32]) -> Result<()> {
    let base_then = |start| std::iter::once(0).chain(start..start + JOINTS as i32 - 1);
    if !types
        .iter()
        .copied()
        .eq((0..JOINTS).map(|j| if j == 0 { 0 } else { 3 }))
        || !positions.iter().copied().eq(base_then(7))
        || !rates.iter().copied().eq(base_then(6))
    {
        return Err("expected one free base followed by the paired Velocity2 hinges".into());
    }
    Ok(())
}

/// The factor plan already established the row starts from the DOF tree.
/// Verify Warp's per-cell index before using it to fetch world-local damping.
fn check_rows(diagonal: &[i32], rows: &[i32]) -> Result<()> {
    let mut row = 0;
    for (cell, &actual) in rows.iter().enumerate() {
        if diagonal.get(row + 1) == Some(&(cell as i32)) {
            row += 1;
        }
        if actual != row as i32 {
            return Err("qM_fullm_i differs from the checked packed mass layout".into());
        }
    }
    Ok(())
}

pub(crate) struct BacklashIntegration {
    derivative: Launch,
    implicit: BacklashInertia,
    velocity: Launch,
    position: Launch,
    time: Launch,
    warm_start: Launch,
}

impl BacklashIntegration {
    pub(crate) fn new(
        driver: &CudaDriver,
        cubin: &Path,
        inertia: &Path,
        b: &Bindings,
    ) -> Result<Self> {
        use Arg::{Address, Unsigned};
        let implicit = BacklashInertia::implicit(driver, inertia, b)?;
        check_rows(
            &b.read_model_i32(driver, "dof_Madr", &[DOFS])?,
            &b.read_model_i32(driver, "qM_fullm_i", &[CELLS])?,
        )?;
        check_joints(
            &b.read_model_i32(driver, "jnt_type", &[JOINTS])?,
            &b.read_model_i32(driver, "jnt_qposadr", &[JOINTS])?,
            &b.read_model_i32(driver, "jnt_dofadr", &[JOINTS])?,
        )?;
        let module = driver.load_cubin(cubin)?;
        let n = b.worlds;
        let worlds = u32::try_from(n)?;
        let grid = |width| (worlds * width as u32).div_ceil(BLOCK);
        let status = b.data_i32("status", &[1])?;
        let step = b.model("timestep", &[1])?;
        let launch = |name, width, inputs: &[CUdeviceptr]| {
            let mut args = vec![Unsigned(worlds), Address(status), Address(step)];
            args.extend(inputs.iter().copied().map(Address));
            Launch::new(driver, module, name, grid(width), BLOCK, args)
        };
        let velocity = b.data("qvel", &[n, DOFS])?;
        Ok(Self {
            derivative: launch(
                "BacklashImplicitMass",
                CELLS,
                &[
                    b.model_i32("qM_fullm_i", &[CELLS])?,
                    b.model_i32("dof_Madr", &[DOFS])?,
                    b.model("dof_damping", &[n, DOFS])?,
                    b.data("qM", &[n, 1, CELLS])?,
                    b.data("implicit_mass", &[n, 1, CELLS])?,
                ],
            )?,
            implicit,
            velocity: launch(
                "BacklashAdvanceVelocity",
                DOFS,
                &[b.data("implicit_acceleration", &[n, DOFS])?, velocity],
            )?,
            position: launch(
                "BacklashPosition",
                JOINTS,
                &[
                    b.model_i32("jnt_qposadr", &[JOINTS])?,
                    b.model_i32("jnt_dofadr", &[JOINTS])?,
                    velocity,
                    b.data("qpos", &[n, DOFS + 1])?,
                ],
            )?,
            time: launch("BacklashTime", 1, &[b.data("time", &[n])?])?,
            warm_start: Launch::new(
                driver,
                module,
                "BacklashWarmStart",
                grid(DOFS),
                BLOCK,
                vec![
                    Unsigned(worlds),
                    Address(b.data("qacc", &[n, DOFS])?),
                    Address(b.data("qacc_warmstart", &[n, DOFS])?),
                ],
            )?,
        })
    }

    pub(crate) fn stages(&self) -> [CudaGraphStage<'_>; 7] {
        let [factor, solve] = self.implicit.at(&[0], &[1]);
        [
            self.derivative.stage(&[]),
            factor,
            solve,
            self.velocity.stage(&[2]),
            self.position.stage(&[3]),
            self.time.stage(&[4]),
            self.warm_start.stage(&[5]),
        ]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reject_ball_or_overlapping_hinge_writes() {
        let mut types = [3; JOINTS];
        types[0] = 0;
        let mut positions = std::iter::once(0).chain(7..35).collect::<Vec<_>>();
        let rates = std::iter::once(0).chain(6..34).collect::<Vec<_>>();
        check_joints(&types, &positions, &rates).unwrap();
        types[1] = 1;
        assert!(check_joints(&types, &positions, &rates).is_err());
        types[1] = 3;
        positions[1] = 6;
        assert!(check_joints(&types, &positions, &rates).is_err());
        assert!(check_joints(&types, &rates, &positions).is_err());
    }

    #[test]
    fn off_diagonal_entries_cannot_borrow_the_next_damping() {
        let starts = [0, 1, 3, 6];
        let mut rows = [0, 1, 1, 2, 2, 2, 3, 3, 3];
        check_rows(&starts, &rows).unwrap();
        rows[5] = 3;
        assert!(check_rows(&starts, &rows).is_err());
        rows[5] = -1;
        assert!(check_rows(&starts, &rows).is_err());
    }
}
