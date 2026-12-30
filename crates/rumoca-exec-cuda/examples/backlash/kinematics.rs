// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Release-specific layout checks for the paired-joint tree. Body 0 is the
//! world, body 1 is welded terrain, and only body 2 has a free joint.

use super::bindings::{Arg, BRANCH_START, BRANCHES, Bindings, Launch, PARENT, Result};
use Arg::{Address, Unsigned};
use rumoca_exec_cuda::{CUdeviceptr, CudaDriver, CudaGraphStage};
use std::path::Path;

const GEOMS: usize = 1852;
const TERRAIN: usize = 1777;
const MOVING: usize = GEOMS - TERRAIN;
const SITE_BODY: [i32; 7] = [2, 7, 11, 11, 11, 11, 16];

/// Every child at level k must finish before its unique parent at k-1.
/// Within each parent, consume siblings in the original body_tree order.
fn reduction(parent: &[i32; 17]) -> Result<[[i32; 5]; 17]> {
    let mut plan = [[0; 5]; 17];
    for (child, &id) in parent.iter().enumerate().skip(1) {
        let i = usize::try_from(id)?;
        if i >= child || plan[i][0] >= 6 || plan[i][1] == 3 {
            return Err("invalid or oversized body tree".into());
        }
        plan[child][0] = plan[i][0] + 1;
        let slot = 2 + plan[i][1] as usize;
        plan[i][slot] = child as i32;
        plan[i][1] += 1;
    }
    Ok(plan)
}

fn checked_plan(driver: &CudaDriver, b: &Bindings) -> Result<CUdeviceptr> {
    let check = |name: &str, expected: &[i32]| -> Result<()> {
        if b.read_model_i32(driver, name, &[expected.len()])? != expected {
            return Err(format!("unsupported Backlash topology: {name}").into());
        }
        Ok(())
    };
    check("body_parentid", &PARENT)?;
    check("body_mocapid", &[-1; 17])?;
    check(
        "body_rootid",
        &[0, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2],
    )?;
    check(
        "body_weldid",
        &[0, 0, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16],
    )?;
    check("body_branch_start", &BRANCH_START)?;
    check("body_branches", &BRANCHES)?;
    let mut joints = vec![0, 0, 1];
    let mut dofs = vec![0, 0, 6];
    let mut jadr = vec![-1, -1, 0];
    let mut dadr = vec![-1, -1, 0];
    let mut jbody = vec![2];
    let mut dbody = vec![2; 6];
    let mut parent = vec![-1, 0, 1, 2, 3, 4];
    for (body, &pid) in PARENT.iter().enumerate().skip(3) {
        joints.push(2);
        dofs.push(2);
        jadr.push(jbody.len() as i32);
        dadr.push(dbody.len() as i32);
        parent.push(dadr[pid as usize] + dofs[pid as usize] - 1);
        parent.push(dadr[body]);
        jbody.extend([body as i32; 2]);
        dbody.extend([body as i32; 2]);
    }
    check("body_jntadr", &jadr)?;
    check("body_jntnum", &joints)?;
    check("body_dofadr", &dadr)?;
    check("body_dofnum", &dofs)?;
    check("jnt_bodyid", &jbody)?;
    check("jnt_type", &[&[0][..], &[3; 28]].concat())?;
    check(
        "jnt_qposadr",
        &std::iter::once(0).chain(7..35).collect::<Vec<_>>(),
    )?;
    check(
        "jnt_dofadr",
        &std::iter::once(0).chain(6..34).collect::<Vec<_>>(),
    )?;
    check("dof_bodyid", &dbody)?;
    check("dof_parentid", &parent)?;
    // qM stores each DOF followed by all its ancestors, diagonal first.
    let packed = b.read_model_i32(driver, "dof_Madr", &[34])?;
    let mut cell = 0;
    for (dof, &offset) in packed.iter().enumerate() {
        if cell != offset {
            return Err("invalid sparse qM offset".into());
        }
        let mut node = dof as i32;
        while node >= 0 {
            node = parent[node as usize];
            cell += 1;
        }
    }
    if cell != 335 {
        return Err("unexpected packed qM length".into());
    }
    let plan = reduction(&PARENT)?;
    let bytes: Vec<u8> = plan
        .into_iter()
        .flatten()
        .flat_map(i32::to_ne_bytes)
        .collect();
    let address = driver.alloc_bytes(bytes.len())?;
    driver.copy_bytes_h2d(address, &bytes)?;
    Ok(address)
}

fn suffixes(b: &Bindings, driver: &CudaDriver) -> Result<[Arg; 6]> {
    let geoms = b.read_model_i32(driver, "geom_bodyid", &[GEOMS])?;
    let sites = b
        .model
        .get("site_bodyid")
        .and_then(|a| a.shape.first())
        .copied()
        .filter(|&n| n >= SITE_BODY.len())
        .ok_or("missing Backlash sites")?;
    let static_sites = sites - SITE_BODY.len();
    let ids = b.read_model_i32(driver, "site_bodyid", &[sites])?;
    if geoms[..TERRAIN].iter().any(|&body| body != 1)
        || geoms[TERRAIN..].iter().any(|body| !(2..17).contains(body))
        || ids[..static_sites].iter().any(|&body| body != 0)
        || ids[static_sites..] != SITE_BODY
    {
        return Err("expected welded terrain, world origins and moving Backlash suffixes".into());
    }
    // All scalar buffer lengths and address additions were checked by Bindings.
    Ok([
        Address(b.model_i32("geom_bodyid", &[GEOMS])? + 4 * TERRAIN as u64),
        Address(b.model("geom_pos", &[1, GEOMS, 3])? + 12 * TERRAIN as u64),
        Address(b.model("geom_quat", &[1, GEOMS, 4])? + 16 * TERRAIN as u64),
        Address(b.model_i32("site_bodyid", &[sites])? + 4 * static_sites as u64),
        Address(b.model("site_pos", &[1, sites, 3])? + 12 * static_sites as u64),
        Address(b.model("site_quat", &[1, sites, 4])? + 16 * static_sites as u64),
    ])
}

fn transform_launch(
    driver: &CudaDriver,
    module: rumoca_exec_cuda::CUmodule,
    b: &Bindings,
) -> Result<Launch> {
    let n = b.worlds;
    let worlds = u32::try_from(n)?;
    let m = |key: &str, dims: &[usize]| b.model(key, dims).map(Address);
    let d = |key: &str, dims: &[usize]| b.data(key, dims).map(Address);
    let status = Address(b.data_i32("status", &[1])?);
    let mut transforms = vec![
        d("xpos", &[n, 17, 3])?,
        d("xquat", &[n, 17, 4])?,
        m("body_ipos", &[n, 17, 3])?,
        m("body_iquat", &[n, 17, 4])?,
    ];
    transforms.extend(suffixes(b, driver)?);
    transforms.extend([
        d("xmat", &[n, 17, 3, 3])?,
        d("xipos", &[n, 17, 3])?,
        d("ximat", &[n, 17, 3, 3])?,
        d("geom_xpos", &[n, MOVING, 3])?,
        d("geom_xmat", &[n, MOVING, 3, 3])?,
        d("site_xpos", &[n, 7, 3])?,
        d("site_xmat", &[n, 7, 3, 3])?,
        status,
        Unsigned(worlds),
    ]);
    Launch::new(
        driver,
        module,
        "BacklashTransforms",
        (99 * worlds).div_ceil(128),
        128,
        transforms,
    )
}

fn mass_launch(
    driver: &CudaDriver,
    module: rumoca_exec_cuda::CUmodule,
    b: &Bindings,
    plan: Arg,
) -> Result<Launch> {
    let n = b.worlds;
    let worlds = u32::try_from(n)?;
    let m = |key: &str, dims: &[usize]| b.model(key, dims).map(Address);
    let mi = |key: &str, width: usize| b.model_i32(key, &[width]).map(Address);
    let d = |key: &str, dims: &[usize]| b.data(key, dims).map(Address);
    let status = Address(b.data_i32("status", &[1])?);
    Launch::new(
        driver,
        module,
        "BacklashMass",
        worlds,
        64,
        vec![
            plan,
            mi("dof_bodyid", 34)?,
            mi("dof_parentid", 34)?,
            mi("dof_Madr", 34)?,
            m("dof_armature", &[n, 34])?,
            d("cdof", &[n, 34, 6])?,
            d("cinert", &[n, 17, 10])?,
            d("crb", &[n, 17, 10])?,
            d("qM", &[n, 1, 335])?,
            status,
        ],
    )
}

pub(crate) struct Kinematics {
    frames: Launch,
    transforms: Launch,
    spatial: Launch,
    velocity: Launch,
    mass: Launch,
}

impl Kinematics {
    pub(crate) fn new(driver: &CudaDriver, cubin: &Path, b: &Bindings) -> Result<Self> {
        b.validate()?;
        let plan = Address(checked_plan(driver, b)?);
        let module = driver.load_cubin(cubin)?;
        let n = b.worlds;
        let worlds = u32::try_from(n)?;
        let m = |key: &str, dims: &[usize]| b.model(key, dims).map(Address);
        let mi = |key: &str, width: usize| b.model_i32(key, &[width]).map(Address);
        let d = |key: &str, dims: &[usize]| b.data(key, dims).map(Address);
        let status = Address(b.data_i32("status", &[1])?);
        let branch_blocks = (4 * worlds).div_ceil(128);
        let frames = Launch::new(
            driver,
            module,
            "BacklashFrames",
            branch_blocks,
            128,
            vec![
                mi("body_branch_start", 5)?,
                mi("body_branches", 18)?,
                mi("body_jntadr", 17)?,
                m("body_pos", &[1, 17, 3])?,
                m("body_quat", &[1, 17, 4])?,
                m("jnt_pos", &[1, 29, 3])?,
                m("jnt_axis", &[1, 29, 3])?,
                m("qpos0", &[1, 35])?,
                d("qpos", &[n, 35])?,
                d("xpos", &[n, 17, 3])?,
                d("xquat", &[n, 17, 4])?,
                d("xanchor", &[n, 29, 3])?,
                d("xaxis", &[n, 29, 3])?,
                status.clone(),
                Unsigned(worlds),
            ],
        )?;
        let transforms = transform_launch(driver, module, b)?;
        let spatial = Launch::new(
            driver,
            module,
            "BacklashSpatial",
            worlds,
            32,
            vec![
                plan.clone(),
                mi("body_rootid", 17)?,
                d("xmat", &[n, 17, 3, 3])?,
                d("xipos", &[n, 17, 3])?,
                d("ximat", &[n, 17, 3, 3])?,
                d("xanchor", &[n, 29, 3])?,
                d("xaxis", &[n, 29, 3])?,
                m("body_mass", &[n, 17])?,
                m("body_subtreemass", &[n, 17])?,
                m("body_inertia", &[n, 17, 3])?,
                d("subtree_com", &[n, 17, 3])?,
                d("cinert", &[n, 17, 10])?,
                d("cdof", &[n, 34, 6])?,
                status.clone(),
            ],
        )?;
        let velocity = Launch::new(
            driver,
            module,
            "BacklashVelocity",
            branch_blocks,
            128,
            vec![
                mi("body_branch_start", 5)?,
                mi("body_branches", 18)?,
                mi("body_dofadr", 17)?,
                d("cdof", &[n, 34, 6])?,
                d("qvel", &[n, 34])?,
                d("cvel", &[n, 17, 6])?,
                d("cdof_dot", &[n, 34, 6])?,
                status.clone(),
                Unsigned(worlds),
            ],
        )?;
        let mass = mass_launch(driver, module, b, plan)?;
        Ok(Self {
            frames,
            transforms,
            spatial,
            velocity,
            mass,
        })
    }

    pub(crate) fn stages(&self) -> [CudaGraphStage<'_>; 5] {
        [
            self.frames.stage(&[]),
            self.transforms.stage(&[0]),
            self.spatial.stage(&[1]),
            self.velocity.stage(&[2]),
            self.mass.stage(&[2]),
        ]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ordered_plan_keeps_all_three_children_and_six_levels() {
        let plan = reduction(&PARENT).unwrap();
        assert_eq!(plan[0], [0, 2, 1, 2, 0]);
        assert_eq!(plan[2], [1, 3, 3, 8, 12]);
        assert_eq!(plan[16][0], 6);
        for bad in [0, 3, -1] {
            let mut parent = PARENT;
            parent[3] = bad;
            if bad == 0 {
                parent[4] = 0;
            }
            assert!(reduction(&parent).is_err());
        }
    }
}
