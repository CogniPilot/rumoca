// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Sparse pyramidal constraints. Adapted from MuJoCo Warp 3.8.1
//! constraint.py, Copyright 2025 The Newton Developers. Array strides include
//! the reference's padding for D and the packed sparse columns.

use super::bindings::{Arg, Bindings, Launch, Result};
use rumoca_exec_cuda::{CudaDriver, CudaGraphStage};
use std::path::Path;

const BLOCK: u32 = 256;
const ROWS: usize = 1500;
const GEOMS: usize = 1852;
const CAPACITY: usize = 200;

fn check_paths(parent: &[i32], first: &[i32], count: &[i32]) -> Result<()> {
    // Both counting and writing stop when the descending paths first meet.
    // A strict ordering rules out cycles, repeated columns and unsafe indices.
    if parent.len() != 34
        || first.len() != 17
        || count.len() != 17
        || parent
            .iter()
            .enumerate()
            .any(|(i, &p)| p < -1 || p >= i as i32)
        || first.iter().zip(count).any(|(&start, &len)| {
            if len == 0 {
                start != -1
            } else {
                start < 0 || len < 0 || start.checked_add(len).is_none_or(|end| end > 34)
            }
        })
    {
        return Err("invalid descending sparse constraint paths".into());
    }
    Ok(())
}

fn check_layout(driver: &CudaDriver, b: &Bindings) -> Result<()> {
    let read = |name, n| b.read_model_i32(driver, name, &[n]);
    check_paths(
        &read("dof_parentid", 34)?,
        &read("body_dofadr", 17)?,
        &read("body_dofnum", 17)?,
    )?;
    for (name, len, bound) in [
        ("body_rootid", 17, 17),
        ("body_weldid", 17, 17),
        ("geom_bodyid", GEOMS, 17),
        ("jnt_qposadr", 29, 35),
        ("jnt_dofadr", 29, 34),
    ] {
        if read(name, len)?.iter().any(|v| !(0..bound).contains(v)) {
            return Err(format!("out-of-range constraint index in {name}").into());
        }
    }
    if !read("jnt_limited_slide_hinge_adr", 28)?
        .into_iter()
        .eq(1..29)
    {
        return Err("expected limits on the 28 paired hinges".into());
    }
    Ok(())
}

struct Layout<'a> {
    b: &'a Bindings,
    columns: usize,
}

impl Layout<'_> {
    fn header(&self, sparse: bool) -> Result<Vec<Arg>> {
        let mut args = vec![Arg::Unsigned(self.b.worlds as u32)];
        if sparse {
            args.push(Arg::Unsigned(self.columns as u32));
        }
        args.push(Arg::Address(self.b.data_i32("status", &[1])?));
        Ok(args)
    }

    // A stride of zero broadcasts an immutable field. Per-world randomized
    // values stay in the caller's storage and are read on every solve.
    fn broadcast(&self, name: &str, count: usize, width: usize) -> Result<[Arg; 2]> {
        let b = self.b;
        let batches = if b.model.get(name).and_then(|a| a.shape.first()) == Some(&1) {
            1
        } else {
            b.worlds
        };
        let address = b.model(name, &[batches, count, width])?;
        let stride = if batches == 1 { 0 } else { count * width };
        Ok([Arg::Address(address), Arg::Unsigned(u32::try_from(stride)?)])
    }

    fn rows(&self) -> Result<[Arg; 8]> {
        let b = self.b;
        let n = b.worlds;
        let shape = &[n, ROWS];
        Ok([
            b.data_i32("efc_type", shape)?,
            b.data_i32("efc_id", shape)?,
            b.data("efc_pos", shape)?,
            b.data("efc_margin", shape)?,
            b.data("efc_vel", shape)?,
            b.data("efc_aref", shape)?,
            b.data("efc_D", &[n, ROWS.next_multiple_of(16)])?,
            b.data("efc_frictionloss", shape)?,
        ]
        .map(Arg::Address))
    }

    fn clear(&self) -> Result<Vec<Arg>> {
        let b = self.b;
        let mut args = self.header(false)?;
        args.push(Arg::Address(b.data_i32("nacon", &[1])?));
        args.push(Arg::Address(b.data_i32("ncollision", &[1])?));
        for key in ["ne", "nf", "nl", "nefc", "efc_nnz"] {
            args.push(Arg::Address(b.data_i32(key, &[b.worlds])?));
        }
        Ok(args)
    }

    fn joint(&self, limit: bool) -> Result<Vec<Arg>> {
        use Arg::Address;
        let b = self.b;
        let n = b.worlds;
        let mut args = self.header(true)?;
        args.extend(
            [
                b.model("timestep", &[1])?,
                b.data("qvel", &[n, 34])?,
                b.model("dof_invweight0", &[n, 34])?,
            ]
            .map(Address),
        );
        if limit {
            args.extend(
                [
                    b.model("jnt_solref", &[1, 29, 2])?,
                    b.model("jnt_solimp", &[1, 29, 5])?,
                    b.data("qpos", &[n, 35])?,
                    b.model_i32("jnt_limited_slide_hinge_adr", &[28])?,
                    b.model_i32("jnt_qposadr", &[29])?,
                    b.model_i32("jnt_dofadr", &[29])?,
                ]
                .map(Address),
            );
            args.extend(self.broadcast("jnt_range", 29, 2)?);
            args.push(Address(b.model("jnt_margin", &[1, 29])?));
        } else {
            args.extend(
                [
                    b.model("dof_solref", &[1, 34, 2])?,
                    b.model("dof_solimp", &[1, 34, 5])?,
                    b.model("dof_frictionloss", &[n, 34])?,
                ]
                .map(Address),
            );
        }
        args.extend(
            [
                b.data_i32(if limit { "nl" } else { "nf" }, &[n])?,
                b.data_i32("nefc", &[n])?,
                b.data_i32("efc_nnz", &[n])?,
                b.data_i32("efc_J_rownnz", &[n, ROWS])?,
                b.data_i32("efc_J_rowadr", &[n, ROWS])?,
                b.data_i32("efc_J_colind", &[n, 1, self.columns])?,
                b.data("efc_J", &[n, 1, self.columns])?,
            ]
            .map(Address),
        );
        args.extend(self.rows()?);
        Ok(args)
    }

    fn contacts(&self, sparse: bool) -> Result<Vec<Arg>> {
        let b = self.b;
        let cap = CAPACITY * b.worlds;
        let mut args = self.header(sparse)?;
        args.extend(
            [
                b.data_i32("nacon", &[1])?,
                b.data_i32("candidate_index", &[cap])?,
                b.data_i32("collision_worldid", &[cap])?,
                b.data_i32("collision_pair", &[cap, 2])?,
                b.data("contact", &[cap, 14])?,
                b.model_i32("geom_bodyid", &[GEOMS])?,
            ]
            .map(Arg::Address),
        );
        if sparse {
            for name in ["body_weldid", "body_dofadr", "body_dofnum"] {
                args.push(Arg::Address(b.model_i32(name, &[17])?));
            }
            args.push(Arg::Address(b.model_i32("dof_parentid", &[34])?));
        }
        Ok(args)
    }

    fn init(&self) -> Result<Vec<Arg>> {
        let b = self.b;
        let n = b.worlds;
        let cap = CAPACITY * n;
        let mut args = self.contacts(true)?;
        args.extend(
            [
                b.data_i32("ncollision", &[1])?,
                b.data_i32("collision_pairid", &[cap, 2])?,
                b.model_i32("geom_priority", &[GEOMS])?,
            ]
            .map(Arg::Address),
        );
        args.extend(self.broadcast("geom_friction", GEOMS, 3)?);
        args.extend(
            [
                b.model("geom_solref", &[1, GEOMS, 2])?,
                b.model("geom_solimp", &[1, GEOMS, 5])?,
                b.data("contact_friction", &[cap, 5])?,
                b.data("contact_solref", &[cap, 2])?,
                b.data("contact_solimp", &[cap, 5])?,
                b.data_i32("contact_efc_address", &[cap, 4])?,
                b.data_i32("nefc", &[n])?,
                b.data_i32("efc_nnz", &[n])?,
                b.data_i32("efc_J_rownnz", &[n, ROWS])?,
                b.data_i32("efc_J_rowadr", &[n, ROWS])?,
                b.data_i32("efc_id", &[n, ROWS])?,
            ]
            .map(Arg::Address),
        );
        Ok(args)
    }

    fn jacobian(&self) -> Result<Vec<Arg>> {
        let b = self.b;
        let n = b.worlds;
        let cap = CAPACITY * n;
        let mut args = self.contacts(true)?;
        args.extend(
            [
                b.model_i32("body_rootid", &[17])?,
                b.data("subtree_com", &[n, 17, 3])?,
                b.data("cdof", &[n, 34, 6])?,
                b.data("qvel", &[n, 34])?,
                b.data("contact_friction", &[cap, 5])?,
                b.data_i32("contact_efc_address", &[cap, 4])?,
                b.data_i32("efc_J_rownnz", &[n, ROWS])?,
                b.data_i32("efc_J_rowadr", &[n, ROWS])?,
                b.data_i32("efc_J_colind", &[n, 1, self.columns])?,
                b.data("efc_J", &[n, 1, self.columns])?,
                b.data("efc_Jqvel", &[n, ROWS])?,
            ]
            .map(Arg::Address),
        );
        Ok(args)
    }

    fn update(&self) -> Result<Vec<Arg>> {
        let b = self.b;
        let n = b.worlds;
        let cap = CAPACITY * n;
        let mut args = self.contacts(false)?;
        args.extend(
            [
                b.model("body_invweight0", &[n, 17, 2])?,
                b.model("impratio_invsqrt", &[1])?,
                b.model("timestep", &[1])?,
                b.data("contact_friction", &[cap, 5])?,
                b.data("contact_solref", &[cap, 2])?,
                b.data("contact_solimp", &[cap, 5])?,
                b.data_i32("contact_efc_address", &[cap, 4])?,
                b.data("efc_Jqvel", &[n, ROWS])?,
            ]
            .map(Arg::Address),
        );
        args.extend(self.rows()?);
        Ok(args)
    }
}

pub(crate) struct BacklashConstraint([Launch; 6]);

impl BacklashConstraint {
    pub(crate) fn new(driver: &CudaDriver, cubin: &Path, b: &Bindings) -> Result<Self> {
        check_layout(driver, b)?;
        let columns = *b
            .data
            .get("efc_J")
            .and_then(|a| a.shape.last())
            .ok_or("missing efc_J")?;
        // Every launch and flat offset uses u32. The largest reads are the
        // per-world dynamic friction tensor and packed Jacobian values.
        let stride = columns.max(GEOMS * 3);
        if b.worlds == 0 || b.worlds > u32::MAX as usize / stride {
            return Err("Velocity2 constraint offsets overflow".into());
        }
        let p = Layout { b, columns };
        let module = driver.load_cubin(cubin)?;
        let kernel = |name, width: u32, args| {
            let grid = (b.worlds as u32 * width).div_ceil(BLOCK);
            Launch::new(driver, module, name, grid, BLOCK, args)
        };
        Ok(Self([
            kernel("BacklashZeroRows", 1, p.clear()?)?,
            kernel("BacklashDryRows", 34, p.joint(false)?)?,
            kernel("BacklashLimitRows", 28, p.joint(true)?)?,
            kernel("BacklashContactInit", CAPACITY as u32, p.init()?)?,
            kernel("BacklashContactJac", 4 * CAPACITY as u32, p.jacobian()?)?,
            kernel("BacklashContactUpdate", 4 * CAPACITY as u32, p.update()?)?,
        ]))
    }

    pub(crate) fn stages(&self) -> [CudaGraphStage<'_>; 6] {
        const PREVIOUS: [&[usize]; 6] = [&[], &[0], &[1], &[2], &[3], &[4]];
        std::array::from_fn(|i| self.0[i].stage(PREVIOUS[i]))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sparse_prefixes_cannot_cycle_or_escape_the_tree() {
        let mut parent = std::array::from_fn::<_, 34, _>(|k| k as i32 - 1);
        let mut first = [0; 17];
        let mut count = [2; 17];
        assert!(check_paths(&parent, &first, &count).is_ok());
        parent[16] = 16;
        assert!(check_paths(&parent, &first, &count).is_err());
        parent[16] = -2;
        assert!(check_paths(&parent, &first, &count).is_err());
        parent[16] = 0;
        first[2] = 33;
        assert!(check_paths(&parent, &first, &count).is_err());
        first[2] = i32::MAX;
        assert!(check_paths(&parent, &first, &count).is_err());
        first[2] = -1;
        count[2] = 0;
        assert!(check_paths(&parent, &first, &count).is_ok());
    }
}
