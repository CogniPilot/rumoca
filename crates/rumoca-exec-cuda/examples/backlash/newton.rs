// SPDX-License-Identifier: Apache-2.0
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.

//! Verify the sparse matvec and Hessian scatter tables before graph capture.
//! The diagonal-first traversal matches MuJoCo Warp 3.8.1 io.py.

use super::bindings::{Arg, Bindings, Launch, Result};
use super::inertia::{CELLS, DOFS};
use rumoca_exec_cuda::{CudaDriver, CudaGraphStage};
use std::path::Path;

const GATHER: usize = 2 * CELLS - DOFS;
const CAPACITY: usize = 1500;
// Cubins predating the schedule symbol and the final constraint mask
// both launched with four warps. Each factor column needs a lane per axis.
const LEGACY_BLOCK: u32 = 128;
const _: () = assert!(DOFS <= 64);

fn newton_threads(symbol: Option<u32>) -> Result<u32> {
    match symbol {
        None => Ok(LEGACY_BLOCK),
        Some(width @ (64 | 96 | 128)) => Ok(width),
        Some(width) => Err(format!("unsupported BacklashNewtonThreads value {width}").into()),
    }
}

fn check_tables(
    parent: &[i32],
    row: &[i32],
    col: &[i32],
    offsets: &[i32],
    source: &[i32],
    addresses: &[i32],
) -> Result<()> {
    let mut count = 0;
    let mut gather = vec![Vec::new(); parent.len()];
    for i in 0..parent.len() {
        if parent[i] < -1 || parent[i] >= i as i32 {
            return Err("invalid mass ancestry".into());
        }
        let mut j = i as i32;
        while j >= 0 {
            if row.get(count) != Some(&(i as i32)) || col.get(count) != Some(&j) {
                return Err("mass scatter does not enumerate ancestors exactly once".into());
            }
            gather[i].push((j, count as i32));
            if i != j as usize {
                gather[j as usize].push((i as i32, count as i32));
            }
            count += 1;
            j = parent[j as usize];
        }
    }
    let mut cursor = 0;
    for (i, terms) in gather.iter().enumerate() {
        if offsets.get(i) != Some(&(cursor as i32)) {
            return Err("invalid sparse mass gather offset".into());
        }
        for &(j, a) in terms {
            if source.get(cursor) != Some(&j) || addresses.get(cursor) != Some(&a) {
                return Err("invalid sparse mass gather order".into());
            }
            cursor += 1;
        }
    }
    if offsets.len() != parent.len() + 1
        || offsets.last() != Some(&(cursor as i32))
        || row.len() != count
        || col.len() != count
        || source.len() != cursor
        || addresses.len() != cursor
    {
        return Err("invalid sparse mass extent".into());
    }
    Ok(())
}

fn model_args(driver: &CudaDriver, b: &Bindings) -> Result<Vec<Arg>> {
    const TABLES: [(&str, usize); 5] = [
        ("qM_fullm_i", CELLS),
        ("qM_fullm_j", CELLS),
        ("qM_mulm_rowadr", DOFS + 1),
        ("qM_mulm_col", GATHER),
        ("qM_mulm_madr", GATHER),
    ];
    let read = |(key, n)| b.read_model_i32(driver, key, &[n]);
    let [rows, columns, offsets, source, entry] = TABLES.map(read);
    check_tables(
        &read(("dof_parentid", DOFS))?,
        &rows?,
        &columns?,
        &offsets?,
        &source?,
        &entry?,
    )?;
    let mut args = Vec::new();
    for (key, n) in TABLES {
        args.push(Arg::Address(b.model_i32(key, &[n])?));
    }
    for key in ["meaninertia", "tolerance"] {
        let n = if b.model.get(key).is_some_and(|a| a.shape == [1]) {
            1
        } else {
            b.worlds
        };
        args.push(Arg::Address(b.model(key, &[n])?));
        args.push(Arg::Unsigned(u32::from(n > 1)));
    }
    Ok(args)
}

fn data_args(b: &Bindings, width: usize) -> Result<Vec<Arg>> {
    let n = b.worlds;
    let vector = &[n, DOFS];
    let rows = &[n, CAPACITY];
    let padded = &[n, CAPACITY.next_multiple_of(16)];
    let jac = &[n, 1, width];
    Ok(vec![
        b.data("qM", &[n, 1, CELLS])?,
        b.data("qfrc_smooth", vector)?,
        b.data("qacc_smooth", vector)?,
        b.data("qacc_warmstart", vector)?,
        b.data_i32("nefc", &[n])?,
        b.data_i32("nf", &[n])?,
        b.data_i32("efc_J_rownnz", rows)?,
        b.data_i32("efc_J_rowadr", rows)?,
        b.data_i32("efc_J_colind", jac)?,
        b.data("efc_J", jac)?,
        b.data("efc_D", padded)?,
        b.data("efc_aref", rows)?,
        b.data("efc_frictionloss", rows)?,
        b.data("efc_force", rows)?,
        b.data_i32("efc_state", padded)?,
        b.data("newton_rows", &[n, CAPACITY, 5])?,
        b.data("qacc", vector)?,
        b.data("Ma", vector)?,
        b.data("qfrc_constraint", vector)?,
        b.data_i32("solver_niter", &[n])?,
        b.data_i32("newton_last", &[1])?,
    ]
    .into_iter()
    .map(Arg::Address)
    .collect())
}

pub(crate) struct BacklashNewton([Launch; 3]);

impl BacklashNewton {
    pub(crate) fn new(driver: &CudaDriver, cubin: &Path, b: &Bindings) -> Result<Self> {
        let width = *b
            .data
            .get("efc_J")
            .and_then(|a| a.shape.last())
            .ok_or("missing sparse Jacobian")?;
        if width == 0
            || width > i32::MAX as usize
            || b.worlds > u32::MAX as usize / width.max(CAPACITY * 5)
        {
            return Err("invalid 32-bit Newton array stride".into());
        }
        let n = b.worlds as u32;
        let mut args = vec![
            Arg::Unsigned(width as u32),
            Arg::Address(b.data_i32("status", &[1])?),
        ];
        args.extend(model_args(driver, b)?);
        args.extend(data_args(b, width)?);
        let last = b.data_i32("newton_last", &[1])?;
        let end = vec![
            Arg::Unsigned(n),
            Arg::Address(b.data_i32("solver_niter", &[b.worlds])?),
            Arg::Address(last),
            Arg::Address(b.data("qfrc_constraint", &[b.worlds, DOFS])?),
        ];
        let module = driver.load_cubin(cubin)?;
        let symbol = driver.optional_global_u32(module, "BacklashNewtonThreads")?;
        let block = newton_threads(symbol)?;
        let launch = |name, grid, block, args| Launch::new(driver, module, name, grid, block, args);
        Ok(Self([
            launch("BacklashBeginNewton", 1, 1, vec![Arg::Address(last)])?,
            launch("BacklashNewton", n, block, args)?,
            launch(
                "BacklashEndNewton",
                (n * DOFS as u32).div_ceil(LEGACY_BLOCK),
                LEGACY_BLOCK,
                end,
            )?,
        ]))
    }

    pub(crate) fn stages(&self) -> [CudaGraphStage<'_>; 3] {
        [
            self.0[0].stage(&[]),
            self.0[1].stage(&[0]),
            self.0[2].stage(&[1]),
        ]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn newton_launch_follows_the_cubin() {
        assert_eq!(newton_threads(None).unwrap(), 128);
        for width in [64, 96, 128] {
            assert_eq!(newton_threads(Some(width)).unwrap(), width);
        }
        for width in [0, 32, 33, 34, 63, 65, 160, u32::MAX] {
            assert!(newton_threads(Some(width)).is_err());
        }
    }

    #[test]
    fn sparse_mass_contract_checks_order_and_exclusive_writes() {
        let parent = [-1, 0, 0];
        let row = [0, 1, 1, 2, 2];
        let col = [0, 1, 0, 2, 0];
        let cursor = [0, 3, 5, 7];
        let input = [0, 1, 2, 1, 0, 2, 0];
        let addr = [0, 2, 4, 1, 2, 3, 4];
        assert!(check_tables(&parent, &row, &col, &cursor, &input, &addr).is_ok());
        let bad = |r: &[i32], c: &[i32], x: &[i32], a: &[i32]| {
            check_tables(&parent, r, &col, c, x, a).is_err()
        };
        assert!(bad(&[0, 1, 1, 2, 1], &cursor, &input, &addr));
        assert!(bad(&row, &[0, 2, 5, 7], &input, &addr));
        assert!(bad(
            &row,
            &cursor,
            &[0, 2, 1, 1, 0, 2, 0],
            &[0, 4, 2, 1, 2, 3, 4]
        ));
        assert!(bad(&row, &cursor, &input, &addr[..6]));
        assert!(check_tables(&[-1, 1, 0], &row, &col, &cursor, &input, &addr).is_err());
    }
}
