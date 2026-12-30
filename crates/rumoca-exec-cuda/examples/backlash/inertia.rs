// SPDX-License-Identifier: Apache-2.0
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.

//! Check the two packed representations and the depth schedule once before
//! graph capture. Schedule adapted from MuJoCo Warp 3.8.1, _src/io.py.

use super::bindings::{Arg, Bindings, Launch, Result};
use rumoca_exec_cuda::{CudaDriver, CudaGraphStage};
use std::path::Path;

pub(super) const DOFS: usize = 34;
pub(super) const CELLS: usize = 335;
const EDGES: usize = CELLS - DOFS;
const LEVELS: usize = 15;
const BLOCK: u32 = 64;

#[derive(Default)]
struct Pattern {
    rows: Vec<i32>,
    lengths: Vec<i32>,
    columns: Vec<i32>,
    from_mass: Vec<i32>,
    edges: Vec<i32>,
    offsets: Vec<i32>,
}

impl Pattern {
    /// Reconstruct all ancestors from the parent array. One level updates a
    /// single prefix of each source row, so no lane reads a concurrent write.
    fn build(parent: &[i32]) -> Result<Self> {
        let mut result = Self::default();
        let mut levels = vec![Vec::new(); parent.len()];
        for k in 0..parent.len() {
            if !(if k == 0 {
                parent[k] == -1
            } else {
                (0..k as i32).contains(&parent[k])
            }) {
                return Err("inertia requires a parent-ordered free tree".into());
            }
            let mut chain = vec![k as i32];
            let mut i = parent[k];
            while i >= 0 {
                chain.push(i);
                i = parent[i as usize];
            }
            let start = result.columns.len() as i32;
            let size = chain.len() as i32;
            result.rows.push(start);
            result.lengths.push(size);
            result.columns.extend(chain.iter().rev());
            result.from_mass.extend((start..start + size).rev());
            for (depth, &ancestor) in chain[1..].iter().rev().enumerate() {
                levels[depth].extend([ancestor, k as i32, start + depth as i32]);
            }
        }
        result.offsets.push(0);
        for level in levels.into_iter().take_while(|level| !level.is_empty()) {
            if level.len() / 3 > BLOCK as usize {
                return Err("an inertia level exceeds the block size".into());
            }
            result.edges.extend(level);
            result.offsets.push((result.edges.len() / 3) as i32);
        }
        Ok(result)
    }

    fn check(driver: &CudaDriver, b: &Bindings) -> Result<()> {
        let p = Self::build(&b.read_model_i32(driver, "dof_parentid", &[DOFS])?)?;
        for (name, expected, shape) in [
            ("dof_Madr", &p.rows, &[DOFS][..]),
            ("M_rowadr", &p.rows, &[DOFS]),
            ("M_rownnz", &p.lengths, &[DOFS]),
            ("M_colind", &p.columns, &[CELLS]),
            ("mapM2M", &p.from_mass, &[CELLS]),
            ("qLD_all_updates", &p.edges, &[EDGES, 3]),
            ("qLD_level_offsets", &p.offsets, &[LEVELS + 1]),
        ] {
            if &b.read_model_i32(driver, name, shape)? != expected {
                return Err(format!("inertia ancestry mismatch in {name}").into());
            }
        }
        Ok(())
    }
}

/// The two sparse solves have the same symbolic factors and distinct storage.
/// In particular the implicit solve must preserve the original qLD and qM.
struct System {
    mass: &'static str,
    factor: &'static str,
    inverse: &'static str,
    rhs: &'static str,
    acceleration: &'static str,
}

pub(crate) struct BacklashInertia {
    factor: Launch,
    solve: Launch,
}

impl BacklashInertia {
    pub(crate) fn new(driver: &CudaDriver, cubin: &Path, b: &Bindings) -> Result<Self> {
        Self::build(
            driver,
            cubin,
            b,
            System {
                mass: "qM",
                factor: "qLD",
                inverse: "qLDiagInv",
                rhs: "qfrc_smooth",
                acceleration: "qacc_smooth",
            },
        )
    }

    pub(super) fn implicit(driver: &CudaDriver, cubin: &Path, b: &Bindings) -> Result<Self> {
        Self::build(
            driver,
            cubin,
            b,
            System {
                mass: "implicit_mass",
                factor: "implicit_lower",
                inverse: "implicit_inverse",
                rhs: "Ma",
                acceleration: "implicit_acceleration",
            },
        )
    }

    fn build(driver: &CudaDriver, cubin: &Path, b: &Bindings, system: System) -> Result<Self> {
        use Arg::{Address, Unsigned};
        Pattern::check(driver, b)?;
        let module = driver.load_cubin(cubin)?;
        let worlds = b.worlds;
        let n = u32::try_from(worlds)?;
        let nodes = b.model_i32("qLD_all_updates", &[EDGES, 3])?;
        let offsets = b.model_i32("qLD_level_offsets", &[LEVELS + 1])?;
        let lower = b.data(system.factor, &[worlds, 1, CELLS])?;
        let inverse = b.data(system.inverse, &[worlds, DOFS])?;
        let status = b.data_i32("status", &[1])?;
        let launch = |name: &str, mut args: Vec<Arg>| {
            args.extend([
                Address(status),
                Unsigned(DOFS as u32),
                Unsigned(CELLS as u32),
                Unsigned(LEVELS as u32),
            ]);
            Launch::new(driver, module, name, n, BLOCK, args)
        };
        let factor = launch(
            "BacklashFactor",
            vec![
                Address(b.model_i32("M_rowadr", &[DOFS])?),
                Address(b.model_i32("M_rownnz", &[DOFS])?),
                Address(b.model_i32("mapM2M", &[CELLS])?),
                Address(nodes),
                Address(offsets),
                Address(b.data(system.mass, &[worlds, 1, CELLS])?),
                Address(lower),
                Address(inverse),
            ],
        )?;
        let solve = launch(
            "BacklashSolve",
            vec![
                Address(nodes),
                Address(offsets),
                Address(lower),
                Address(inverse),
                Address(b.data(system.rhs, &[worlds, DOFS])?),
                Address(b.data(system.acceleration, &[worlds, DOFS])?),
            ],
        )?;
        Ok(Self { factor, solve })
    }

    pub(crate) fn stages(&self) -> [CudaGraphStage<'_>; 2] {
        self.at(&[], &[0])
    }

    pub(super) fn at<'a>(
        &'a self,
        prerequisites: &'a [usize],
        factor: &'a [usize],
    ) -> [CudaGraphStage<'a>; 2] {
        [self.factor.stage(prerequisites), self.solve.stage(factor)]
    }
}

pub(super) fn rest_weights(driver: &CudaDriver, cubin: &Path, b: &Bindings) -> Result<Launch> {
    use Arg::Address;
    let assembly = b.read_model_i32(driver, "actuator_trnid", &[14, 2])?;
    let gear = b.model("actuator_gear", &[1, 14, 6])?;
    let mut bytes = [0; 14 * 6 * 4];
    driver.copy_bytes_d2h(&mut bytes, gear)?;
    if !assembly
        .into_iter()
        .eq((0..14).flat_map(|m| [1 + 2 * m, -1]))
        || bytes
            .as_chunks::<24>()
            .0
            .iter()
            .any(|row| row[..4] != 1.0_f32.to_ne_bytes())
    {
        return Err("rest-pose unit response requires the Velocity2 encoder gears".into());
    }
    let n = b.worlds;
    let args = vec![
        Address(b.model_i32("M_rowadr", &[DOFS])?),
        Address(b.model_i32("M_rownnz", &[DOFS])?),
        Address(b.model_i32("M_colind", &[CELLS])?),
        Address(b.model_i32("qLD_all_updates", &[EDGES, 3])?),
        Address(b.model_i32("qLD_level_offsets", &[LEVELS + 1])?),
        Address(b.data("qLD", &[n, 1, CELLS])?),
        Address(b.data("qLDiagInv", &[n, DOFS])?),
        Address(b.data("cdof", &[n, DOFS, 6])?),
        Address(b.data("xipos", &[n, 17, 3])?),
        Address(b.data("subtree_com", &[n, 17, 3])?),
        Address(b.data("rest_dof", &[n, DOFS])?),
        Address(b.data("rest_body", &[n, 17, 2])?),
        Address(b.data("rest_motor", &[n, 14])?),
        Address(b.data_i32("status", &[1])?),
    ];
    Launch::new(
        driver,
        driver.load_cubin(cubin)?,
        "BacklashRestWeights",
        u32::try_from(n)?,
        128,
        args,
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn two_branches_share_only_ancestor_prefixes() {
        let p = Pattern::build(&[-1, 0, 1, 1]).unwrap();
        assert_eq!(p.rows, [0, 1, 3, 6]);
        assert_eq!(p.lengths, [1, 2, 3, 3]);
        assert_eq!(p.columns, [0, 0, 1, 0, 1, 2, 0, 1, 3]);
        assert_eq!(p.from_mass, [0, 2, 1, 5, 4, 3, 8, 7, 6]);
        assert_eq!(p.offsets, [0, 3, 5]);
        assert_eq!(p.edges, [0, 1, 1, 0, 2, 3, 0, 3, 6, 1, 2, 4, 1, 3, 7]);
    }

    #[test]
    fn reject_invalid_parents_and_oversubscribed_levels() {
        for parent in [[0, 0, 1], [-1, -1, 1], [-1, 1, 0], [-1, 2, 1]] {
            assert!(Pattern::build(&parent).is_err());
        }
        let mut wide = vec![0; BLOCK as usize + 2];
        wide[0] = -1;
        assert!(Pattern::build(&wide).is_err());
    }
}
