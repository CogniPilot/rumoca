// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the pre-integration body state and solved contact forces.

use super::bindings::{Arg, Bindings, Launch, Result};
use rumoca_exec_cuda::{CudaDriver, CudaGraphStage};
use std::path::Path;

pub(crate) struct Sensors {
    body: Launch,
    touch: Launch,
}

impl Sensors {
    pub(crate) fn new(driver: &CudaDriver, cubin: &Path, b: &Bindings) -> Result<Self> {
        use Arg::{Address, Unsigned};
        let n = b.worlds;
        let capacity = u32::try_from(n * 200)?;
        let worlds = u32::try_from(n)?;
        let sites = b
            .model
            .get("site_bodyid")
            .and_then(|a| a.shape.first())
            .copied()
            .ok_or("missing site indices")?;
        let imu = sites.checked_sub(7).ok_or("missing IMU site")?;
        let site = b.model("site_quat", &[1, sites, 4])? + 16 * imu as u64;
        let values = b.data("sensordata", &[n, 28])?;
        let status = b.data_i32("status", &[1])?;
        let module = driver.load_cubin(cubin)?;
        let body = vec![
            Unsigned(worlds),
            Address(status),
            Address(b.data("cvel", &[n, 17, 6])?),
            Address(b.data("xipos", &[n, 17, 3])?),
            Address(b.data("subtree_com", &[n, 17, 3])?),
            Address(b.data("ximat", &[n, 17, 3, 3])?),
            Address(b.model("body_mass", &[n, 17])?),
            Address(b.model("body_subtreemass", &[n, 17])?),
            Address(b.model("body_inertia", &[n, 17, 3])?),
            Address(b.data("xquat", &[n, 17, 4])?),
            Address(site),
            Address(b.data("cdof", &[n, 34, 6])?),
            Address(b.data("qvel", &[n, 34])?),
            Address(b.data("qacc", &[n, 34])?),
            Address(b.model("gravity", &[1, 3])?),
            Address(b.data("site_xpos", &[n, 7, 3])?),
            Address(b.data("site_xmat", &[n, 7, 3, 3])?),
            Address(values),
        ];
        let touch = vec![
            Unsigned(worlds),
            Address(status),
            Address(b.data_i32("nacon", &[1])?),
            Address(b.data_i32("candidate_index", &[n * 200])?),
            Address(b.data_i32("collision_pair", &[n * 200, 2])?),
            Address(b.data_i32("collision_worldid", &[n * 200])?),
            Address(b.data("contact", &[n * 200, 14])?),
            Address(b.data("contact_friction", &[n * 200, 5])?),
            Address(b.data_i32("contact_efc_address", &[n * 200, 4])?),
            Address(b.data("efc_force", &[n, 1500])?),
            Address(values),
        ];
        Ok(Self {
            body: Launch::new(driver, module, "BacklashSensors", worlds, 32, body)?,
            touch: Launch::new(
                driver,
                module,
                "BacklashTouch",
                capacity.div_ceil(128),
                128,
                touch,
            )?,
        })
    }

    pub(crate) fn stages(&self) -> [CudaGraphStage<'_>; 2] {
        [self.body.stage(&[]), self.touch.stage(&[0])]
    }
}
